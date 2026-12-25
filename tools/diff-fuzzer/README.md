# TypeLisp differential fuzzer and optional rustc borrow oracle

`main.tl` is a seeded, reproducible TypeLisp program generator for compiler
differential testing. `rustc_oracle.tl` is an optional dev-only paired
ownership/borrow generator that emits matching `.tl` and `.rs` files for local
cross-checking against `rustc`.

## Differential fuzzer

Run the default 500-seed campaign via the thin POSIX wrapper:

```sh
scripts/run-diff-fuzzer.sh --seeds 500
```

Options:
- `--seeds N` (default `500`)
- `--seed-start N` (default `1`)
- `--compiler <path>` (default `target/stage0/typelisp`)
- `--jobs N` (parallel workers; auto-detected by default)
- `--verify-ir` / `--no-verify-ir` (IR verification enabled by default)
- `--out-dir <dir>` (default `target/exp/diff-fuzzer`)
- `--campaign <classic|valid|neg|all|vector>` (default `all`): `classic` is the
  original nine-profile seed mapping (seed `N` generates exactly the program it
  generated before the negative mode existed), `valid` cycles all twelve valid
  profiles, `neg` mutates every seed, and `all` mutates every fourth seed and
  cycles the valid profiles over the rest.

Each valid seed checks:
1. `typelisp check` vs `typelisp build` accept/reject agreement.
2. `typelisp compile --verify-ir` across optimization levels 0, 1, 2 and `s` (when enabled).
   Every fifth seed also compiles without the flag and must give the same
   assembly, or for a mutant the same exit status and diagnostics.
3. Exact exit-code and stdout parity across `--opt-level 0`, `1`, `2` and `s`.
4. Exact `--backend-mode scalar` vs `--backend-mode avx2` parity on SPMD seeds (when the host CPU supports AVX2).
5. Active `tl_arena_poison_enable` execution without traps/crashes on arena,
   enums and generic seeds; enums and generic seeds also report the
   `profile.alloc-live` balance around a scoped arena and fail on a leak.
6. Trap seeds must trap (exit >= 128) with the runtime's `tl: ` trap line on
   stderr and the same exit status, stdout and trap message at
   every optimization level; their in-bounds near misses must run normally.

Generated profiles cover arithmetic/casts/match, nested `while`/`for` with
multi-latch `continue`/`break`, `Box`, `__tl_dyn-array`
(`array-ref`/`set!`/`array-length`/`__tl_array-push!`), structs, `&`/`&mut`
borrows, scoped `with-arena`/`with-scratch`, first-class arenas
(`arena.make`/`in-arena`/`with-escape`/`destroy-safe!` with a
`profile.alloc-live` balance folded into the result), closures (scalar,
reference and `&mut` captures, immediate invocation, struct-field function
values), nested `slice-view`/`slice-mut-view` views with explicit `(& view)`
weakening and `for [i (&mut xs)]`/`for [i (& xs)]` passes, implicit cleanups
(`with` across early-return/`if`/`match`/loop, `let` discharge, with the exact
cleanup count in the reported output), SPMD `foreach`/`spmd-reduce` kernels,
enums with owning payloads (`String`, `Box`, struct, nested boxed enum) moved
through match arms, `_` arms, early returns and struct envelopes
(`enums`), wrapping `i64`/`i32`/`u8` arithmetic followed by one division,
remainder, shift-count, array, negative-index, slice-range, slice-index,
dyn-array or array-write trap or its near miss (`traps`), and comptime-type
template functions (`[comptime T : type]`) taking, picking, borrowing (`&`,
`&mut`) and transforming `i64`, `String`, struct and `Box` arguments
(`generic`).

The generator's `--mode` selects one profile kind: `arith`, `loops`, `borrow`,
`arena`, `spmd`, `mixed`, `closures`, `views`, `cleanup`, `enums`, `traps`,
`generic`, `neg` or `neg-control`; the default `auto` picks one of the nine
classic profiles from the seed.

### Negative (mutation) mode

A negative seed takes the valid `arena` (#7861) or `closures` (#7862) program
for that seed and injects one `mut-probe` function, called from `main`, that
commits exactly one named violation:

| Kind | Variants |
|------|----------|
| `escape-return` | `return` of a fresh `String` out of the scope; by-value `ByteBuf` result of `with-arena`; reference to a scope-local struct |
| `escape-field` | `set!` of an outer struct's `String` or `Box` field |
| `escape-closure` | `set!` of an outer closure variable; closure in a struct field returned; closure handed to a callee that stores it in a global; capturing closure returned from the scope |
| `escape-callee-store` | callee stores the `String` in a global; through an `&mut` struct parameter; `Box` into a global; through a function-value parameter |
| `use-after-destroy` | `String`, `Box` and a struct borrow used after `arena.destroy-safe!` |
| `use-after-rewind` | `Box` and `String` used after `arena.rewind-safe!` |
| `mut-capture-alias` | `&mut` capture live across a read, a `&` borrow, a direct write, or a whole-array copy of the owner |
| `moved-owner-capture` | closure captures a `String`, struct or `Box` already moved into a binding, call or struct |
| `send-borrowed-arena` | channel send of an ordinary-arena value or a scope-allocated value; `destroy-safe!` after sending; thread spawn of a closure made inside the scope |

The escape kinds pick `with-scratch` or `with-arena`, and the site is placed
plain, under `if`, in a `for` loop, in a `match` arm, in an immediately invoked
lambda, under an enclosing `with-arena`, or after an early-return guard. The
manifest label names all of it, for example
`neg-escape-field.v1.loop.scratch`. `--mode neg-control` emits the same
program with the violation replaced by its valid counterpart (`seed_N.ctl.tl`
in a batch).

A mutant passes (`rejected`) when `check` and `build` both exit 1 with one of
the ownership/region diagnostic codes the manifest records for its violation
kind (escape kinds `E0205`, `mut-capture-alias` `E0207`, use-after and
moved-owner kinds `E0208`, `send-borrowed-arena` `E0205`/`E0212`/`E0217`) and
its control is accepted. An accepted mutant (`accepted-mutant`) is a soundness
finding; a crash, a non-1 exit, a `check`/`build` disagreement or a rejection
with another code (`reject-wrong-code`, such as a parse or type error) also
fails. A rejected control (`control-invalid`) means the mutation template
itself is wrong and fails its seed.

### Vector campaign

`--campaign vector` (CI gates `generated-vector-sweep`, the first six families,
and `generated-vector-sweep-gangs`, all later ones) generates one program
per form family (`vector_sweep.tl`): `memory`, `arith`, `bits`, `compare`,
`select`, `mask`, `call` (private SPMD helpers), `lane` (index and lane
identity), `maskreduce` (is any lane active), `fold` (`spmd-reduce` and
`spmd-scan`), `gather`, `shuffle` (with broadcasts) and `domain` (rank 2, a
`foreach` in a loop, a global's bare name as a bound). An item is one form for
one lane type, such as `shl_u16`. It has a `foreach` kernel, the same body in a scalar loop, and a
table of results from the generator's model of SPEC 5.4, 5.5 and 5.15. The model
works on bit patterns, so no compiler output decides what is right. Operands
include the integer limits of each width, NaN, both zeros and both infinities on
either side. Every kernel runs at the lengths 0, 1, width-1, width and width+1
of all three vector widths and at 150, a masked one with no, all and some lanes
selected, and the elements around the written range must keep their fill.

From `lane` on, a result can depend on the gang, so the generator takes the mode
and its model follows the gangs of SPEC 5.15. Folds run from changing start
indexes at more lengths, so that every lane once holds the only element that
decides a minimum, a maximum, `all` or `any`. A minimum or maximum starts from 1,
which elements on either side beat; `all` and `any` also start from the value
that decides them, or a lost start would not show. SPEC lets a SIMD mode group the
additions of a float `spmd-reduce`. Its operands are therefore small multiples
of 1/4, for which every order is exact, or have infinities, a NaN or only
negative zeros, for which every order gives the same class and sign. SPEC
rejects float prefixes. It does not give the gang width of a loop that stores
`bool` (#12813), so `bool` is left out where the lane identity shows.

A form is only worth its operands: there must be none where the expected result
is the same whatever the kernel does. For a new form, damage its scalar loop (drop
a lane, lose the start, shift an index, swap two arrays or arguments) and see that
the table rejects it, for every lane type.

Each program is built in every backend mode at every level. One compiler run
gives the program, the route report (`TYPELISP_MIR_ROUTE_REPORT`) and the IR
(`TYPELISP_IR_REPORT`). What the check needs around the kernels works on bit
patterns and is compiled once per program; each lane type adds one small driver,
and each item only its two kernels. Keep it so: the gate builds every program
sixteen times. For each item:

1. The route report must list the kernel.
2. The verified IR of the kernel must hold the item's vector
   operations with the right lane type and the full lane count (SIMD modes, at
   -O0 and -O2: lowering decides the form, before any optimization).
3. The program must print the model's results. Without AVX-512, set
   `TYPELISP_SDE_BIN` (`scripts/fetch-sde.sh`) to run the avx512 programs under
   Intel SDE. A mode the host cannot execute is only compiled; the run then ends
   with a warning that its results are not checked, and fails in CI.

What does not reach typed MIR as vector code is listed in
`vector.d/<family>.tsv`, one row `item modes targets levels reason`. The
reason is the one of the route report, `no-vector-ir` for a kernel without the
vector operations or the private call it is meant to have, or the error code (`backend` without one) if the mode
rejects the item; then the levels are `-`. The `E0711` rows are valid programs
that the compiler rejects today: a vector mode has no lowering for that form,
and the row has to go when it gets one. The list is exact in both
directions: a new row, a stale row and a changed reason all fail. A wrong
result is never listed.

**Who regenerates the lists, and when:** the author of a compiler change that adds,
removes or renames a row, in the same pull request. If two such changes are open
at once, whoever lands second rebases on `main`, takes either side of a conflict
in `vector.d` and regenerates. Build this checkout's compiler with
`scripts/ci-verify.sh --gates bootstrap-fixpoint`, then run

```sh
scripts/run-diff-fuzzer.sh --campaign vector --write-expected
```

It writes the lists of both targets with `target/bootstrap-fixpoint/stage3` and
lists each cell that is gone or new in `target/exp/diff-fuzzer/changed-rows`. The
change has to explain every one of them. `--seed-start 6 --seeds 1` limits it to one family. A `call`
item has a second name, `ID/helper`, for its private helpers. The gate's own failure is not a reason
to regenerate: a new fallback nobody can explain is a regression, and with a
wrong result nothing is written.

A normal run never writes the lists. It ends with four
negative controls: a wrong expected value, a removed kernel, a missing route
report and a forced fallback each have to fail.

A failing unit is named `SEED.MODE.TARGET`; its program and logs are in
`<out-dir>/failures`. Seeds 0 to 12 are the families in the order above and further seeds repeat
them with random integer operands. From Linux, `--target windows-x86_64
--runner wine` runs the Win64 programs; without `--runner` they are compiled
and checked but not run.

## Optional local rustc differential oracle

`rustc` is never a build dependency. When `rustc` is installed locally, run:

```sh
scripts/run-rustc-oracle.sh --seeds 100
```

If `rustc` is absent from `PATH`, the script skips cleanly with exit code 0.
When `rustc` is available, it compares `typelisp check` against
`rustc --crate-type lib` accept/reject verdicts across 8 paired ownership and
borrow categories and reports the exact agreement rate.
