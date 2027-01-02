#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-gate.sh"
gate_compiler
gate_compiler_absolute
gate_require_compiler
export LC_ALL=C
export DEBUGINFOD_URLS=
for tool in gdb readelf llvm-dwarfdump objcopy objdump; do
    command -v "$tool" >/dev/null || fail "DWARF parameter verification requires $tool"
done
gdb --version | sed -n '1p'
WORK="$ROOT/target/exp/dwarf-params/gate"
FIXTURES="$ROOT/tests/fixtures/dwarf-parameters"
mkdir -p "$WORK/sections"

check_return_cfa() {
    readelf --debug-dump=frames-interp "$1" > "$1.frames"
    awk -v after="$2" -v ret="$3" -v start="${4-}" '
        / FDE / {
            split($NF, bounds, /\.\./)
            active = ((start == "" || bounds[1] == "pc=" start) &&
                      bounds[1] <= "pc=" after && "x" ret < "x" bounds[2])
        }
        active && $1 ~ /^[0-9a-f]+$/ && length($1) == length(after) {
            if ("x" $1 <= "x" after) call_ok = ($2 == "rbp+16" && $NF == "c-8")
            if ("x" $1 > "x" after && "x" $1 < "x" ret && $2 != "rbp+16") early = 1
            if ($1 == ret) ret_ok = ($2 == "rsp+8" && $NF == "c-8")
        }
        END { exit !(call_ok && !early && ret_ok) }
    ' "$1.frames" || fail "$1 wrong CFA at call return 0x$2 or ret 0x$3"
}

# The seventh argument lives on the stack. The caller needs its frame pointer
# through the call and until leave (or the MIR pop), then the entry CFA at ret.
for level in 1 2; do
    exe="$WORK/retstack-$level"
    "$COMPILER" build "$FIXTURES/retstack.tl" --debug --opt-level "$level" -o "$exe"
    gdb -nx -q -batch -ex 'disassemble _tl_retstack_caller' "$exe" > "$exe.dis"
    awk '
        $1 ~ /^0x/ {
            pc = substr($1, 3)
            if ($2 == "<+0>:" && $3 ~ /^pushq?$/ && $4 == "%rbp") start = pc
            if (start && $3 ~ /^movq?$/ && $4 == "%rsp,%rbp") framed = 1
            if (called) { after = pc; called = 0 }
            if (framed && $3 ~ /^movq?$/ && $4 ~ /,\(%rsp\)$/) stacked = 1
            if (stacked && $3 ~ /^callq?$/ && $NF == "<_tl_retstack_pick>") called = 1
            if (after && $3 ~ /^retq?$/ && restored) print start, after, pc
            restored = ($3 ~ /^leaveq?$/ || ($3 ~ /^popq?$/ && $4 == "%rbp"))
        }
    ' "$exe.dis" > "$exe.pcs"
    read -r start after ret < "$exe.pcs" || fail "O$level missing framed pick call and return"
    check_return_cfa "$exe" "$after" "$ret" "$start"
    # Stop at entry before recursion, then at the caller's actual ret.
    gdb -nx -q -batch -ex 'tbreak *_tl_retstack_pick' -ex "tbreak *0x$ret" \
        -ex run -ex 'bt 3' -ex continue -ex 'bt 2' "$exe" > "$exe.gdb" 2>&1
    awk '
        /^#0 / { stop++ }
        stop == 1 && /^#0 .*_tl_retstack_pick / { pick = 1 }
        stop == 1 && /^#1 .*_tl_retstack_caller / { caller = 1 }
        stop == 1 && /^#2 .*_tl_start / { root = 1 }
        stop == 2 && /^#0 .*_tl_retstack_caller / { returning = 1 }
        stop == 2 && /^#1 .*_tl_start / { resumed = 1 }
        END { exit !(pick && caller && root && returning && resumed) }
    ' "$exe.gdb" || fail "O$level lost a frame at pick entry or caller ret"
    # At -O2 `pick` returns early without its frame. Stop at its late prologue,
    # at the call behind it and at the bare ret: every frame stays in sight.
    [ "$level" = 2 ] || continue
    gdb -nx -q -batch -ex 'disassemble _tl_retstack_pick' "$exe" > "$exe.pick"
    awk '
        $1 ~ /^0x/ {
            if (!late && $3 ~ /^pushq?$/ && $4 == "%rbp") { if ($2 == "<+0>:") exit; late=$1 }
            if (!call && $3 ~ /^callq?$/) call=$1
            if (!bare && $3 ~ /^retq?$/ && last !~ /^(pop|leave)/) bare=$1
            last=$3
        }
        END { print late, call, bare }
    ' "$exe.pick" > "$exe.stops"
    read -r late call bare < "$exe.stops" && [ -n "$bare" ] ||
        fail "O$level pick has no late prologue"
    gdb -nx -q -batch -ex "tbreak *$late" -ex "tbreak *$call" -ex "tbreak *$bare" \
        -ex run -ex 'bt 4' -ex continue -ex 'bt 4' -ex continue -ex 'bt 4' "$exe" > "$exe.late" 2>&1
    awk '
        /^#0 / { stop++ }
        /^#0 .*_tl_retstack_pick / { pick++ }
        /^#1 .*_tl_retstack_caller / && stop < 3 { called++ }
        /^#1 .*_tl_retstack_pick / && stop == 3 { again=1 }
        /^#2 .*_tl_retstack_caller / && stop == 3 { outer=1 }
        END { exit !(stop == 3 && pick == 3 && called == 2 && again && outer) }
    ' "$exe.late" || fail "O$level lost a frame around the late prologue of pick"
done

# A closure entry adapter jumps to its target, also when a register argument
# moves to the stack (gsplit). The target sees the closure call as its caller,
# and finishing it returns there.
exe="$WORK/adapter-tail"
"$COMPILER" build tests/integration/closure_adapter_arity/arity.tl --debug --opt-level 2 -o "$exe"
objdump -d --no-show-raw-insn "$exe" > "$exe.dis"
awk '
    $2 ~ /^callq?$/ && $NF == "<_tl_arity_gsplit>" { calls++ }
    $2 ~ /^jmpq?$/ && $NF == "<_tl_arity_gsplit>" { jumps++ }
    END { exit !(calls == 0 && jumps == 1) }
' "$exe.dis" || fail "the gsplit adapter does not jump to its target"
gdb -nx -q -batch -ex 'tbreak *_tl_arity_gsplit' -ex run -ex 'bt 2' -ex finish -ex 'bt 1' \
    "$exe" > "$exe.gdb" 2>&1
awk '
    /^#0 / { stop++ }
    { frame = ($3 == "in") ? $4 : $2 }
    /^#0 / && stop == 1 { entered = (frame ~ /gsplit$/) }
    /^#1 / && stop == 1 { caller = frame }
    /^#0 / && stop == 2 { returned = frame }
    END { exit !(entered && caller != "" && caller != "??" && returned == caller) }
' "$exe.gdb" || fail "gsplit does not return to the closure call"

# An adapter that extends the bool of a C function calls it from a frame: its
# frame CFA must hold through that call, and the entry CFA must be back at its
# ret. The program only needs an address to call.
exe="$WORK/adapter-frame"
printf '%s\n' '(unsafe (extern (flag [a : i64] [b : f64]) : bool (:symbol "adapter_c_flag")))' \
    '(define (ask [f : (-> i64 f64 bool)]) (:cold) : i64 (if (f 1 2.0) 1 2))' \
    '(define (main) : i64 (ask (unsafe flag)))' > "$exe.tl"
"$COMPILER" compile "$exe.tl" --debug --opt-level 2 -o "$exe.s"
"$COMPILER" assemble "$exe.s" -o "$exe.o"
ld -e _tl_start --defsym=adapter_c_flag=0x1000 "$exe.o" -o "$exe"
objdump -d --no-show-raw-insn "$exe" > "$exe.dis"
awk '
    function pad(pc) { return substr("0000000000000000", 1, 16 - length(pc)) pc }
    $1 ~ /^[0-9a-f]+:$/ {
        pc = pad(substr($1, 1, length($1) - 1))
        if (called) { after = pc; calls++ }
        if (after != "" && ret == "" && $2 ~ /^retq?$/) ret = pc
        called = ($2 ~ /^callq?$/ && $NF == "<adapter_c_flag>")
    }
    END { if (calls == 1 && ret != "") print after, ret }
' "$exe.dis" > "$exe.pcs"
read -r after ret < "$exe.pcs" || fail "missing the framed adapter call and return"
check_return_cfa "$exe" "$after" "$ret"

# A package entry's logical owner is empty. Its line table must still use
# the remapped source path, as must declarations from the imported module.
PACKAGE="$WORK/package"
REMAPPED_PACKAGE=/typelisp/dwarf-package
mkdir -p "$PACKAGE/src"
printf '%s\n' '(package (name "dwarfpaths") (version "0.1.0") (kind bin))' > "$PACKAGE/typelisp.pkg"
printf '%s\n' '(import helper)' '(import stdlib.math)' \
    '(define (main) : i64 (- (math.i64-abs (helper.value)) 37))' > "$PACKAGE/src/main.tl"
printf '%s\n' '(define (value) : i64 -37)' > "$PACKAGE/src/helper.tl"
TYPELISP_REMAP_PATH_PREFIX="$PACKAGE=$REMAPPED_PACKAGE" \
    "$COMPILER" build --manifest-path "$PACKAGE/typelisp.pkg" --no-prebuilt-stdlib --debug --opt-level 0
readelf --debug-dump=rawline "$PACKAGE/target/dev/dwarfpaths.o" > "$WORK/package.rawline"
readelf --debug-dump=decodedline "$PACKAGE/target/dev/dwarfpaths.o" > "$WORK/package.decodedline"
grep -F "$REMAPPED_PACKAGE/src/main.tl" "$WORK/package.rawline" ||
    fail "package object has no remapped application file"
grep -F "$REMAPPED_PACKAGE/src/helper.tl" "$WORK/package.rawline" ||
    fail "package object has no remapped import file"
grep -E 'main\.tl[[:space:]]+3[[:space:]]+0x' "$WORK/package.decodedline" ||
    fail "package object has no line row for main"
gdb -nx -q -batch -ex 'info line main' "$PACKAGE/target/dev/dwarfpaths" > "$WORK/package.gdb"
grep -F "Line 3 of \"$REMAPPED_PACKAGE/src/main.tl\" starts at address" "$WORK/package.gdb" ||
    fail "GDB did not locate the package entry"

"$COMPILER" build --manifest-path "$PACKAGE/typelisp.pkg" --no-prebuilt-stdlib --release
"$PACKAGE/target/release/dwarfpaths"
readelf -SW "$PACKAGE/target/release/dwarfpaths.o" > "$WORK/package.release-sections"
if grep -q '\.debug_' "$WORK/package.release-sections"; then
    fail "release package contains debug sections"
fi

TYPELISP_REMAP_PATH_PREFIX="$FIXTURES=/typelisp/dwarf-parameters" \
    "$COMPILER" build "$FIXTURES/main.tl" --debug --opt-level 0 -o "$WORK/debug"
for level in 1 2 s; do
    "$COMPILER" build "$FIXTURES/main.tl" --debug --opt-level "$level" -o "$WORK/optimized-$level"
    readelf --debug-dump=info "$WORK/optimized-$level" > "$WORK/optimized-$level.info"
    if grep -Eq 'DW_TAG_formal_parameter|DW_AT_location' "$WORK/optimized-$level.info"; then
        fail "opt-level $level advertised parameter locations"
    fi
done
"$COMPILER" build "$FIXTURES/main.tl" --opt-level 0 -o "$WORK/plain"

llvm-dwarfdump --verify "$WORK/debug" > "$WORK/verify.txt" 2>&1 || {
    cat "$WORK/verify.txt"
    fail "DWARF verification failed"
}
readelf --debug-dump=info "$WORK/debug" > "$WORK/info.txt"
readelf --debug-dump=rawline "$WORK/debug" > "$WORK/lines.txt"
readelf --debug-dump=loc "$WORK/debug" > "$WORK/locations.txt"
grep -Eq 'Version:[[:space:]]+5' "$WORK/info.txt"
grep -Eq 'DWARF Version:[[:space:]]+5' "$WORK/lines.txt"
grep -F '/typelisp/dwarf-parameters/main.tl' "$WORK/info.txt" >/dev/null
grep -F '/typelisp/dwarf-parameters/helper.tl' "$WORK/lines.txt" >/dev/null
grep -F 'DW_OP_fbreg' "$WORK/locations.txt" >/dev/null
readelf -SW "$WORK/plain" > "$WORK/plain-sections.txt"
if grep -q '\.debug_' "$WORK/plain-sections.txt"; then
    fail "plain build contains debug sections"
fi
gdb -nx -q -batch \
    -ex "set substitute-path /typelisp/dwarf-parameters $FIXTURES" \
    -ex "break 'helper.tl::helper/probe'" \
    -ex run \
    -ex 'info args' \
    -ex 'printf "SIGNED=%d,%d,%d,%lld\n", a, b, c, d' \
    -ex 'printf "UNSIGNED=%u,%u,%u,%llu\n", e, f, g, h' \
    -ex 'printf "BOOL_CHAR=%d,%d\n", ready, mark' \
    -ex 'info line' -ex next -ex 'info line' \
    --args "$WORK/debug" > "$WORK/gdb.txt" 2>&1 || {
    cat "$WORK/gdb.txt"
    fail "GDB could not inspect the debug executable"
}
grep -Fx 'SIGNED=-7,-301,-72001,-10000000301' "$WORK/gdb.txt"
grep -Fx 'UNSIGNED=239,65001,4000000007,18000000000000000001' "$WORK/gdb.txt"
grep -Fx 'BOOL_CHAR=1,81' "$WORK/gdb.txt"
grep -E 'starts at address.*<.*probe' "$WORK/gdb.txt" |
    sed -n 's/^Line \([0-9][0-9]*\).*helper\.tl.*/\1/p' > "$WORK/step-lines.txt"
[ "$(sort -u "$WORK/step-lines.txt" | wc -l)" -eq 2 ] || fail "GDB did not step between source lines"

# The raw entry has not executed the spills yet.
gdb -nx -q -batch -ex 'break *_tl_helper_helper_probe' -ex run -ex 'info args' \
    --args "$WORK/debug" > "$WORK/entry.txt" 2>&1
grep -Fx 'a = <optimized out>' "$WORK/entry.txt"
# At the return instruction, leave has already restored the caller's frame.
gdb -nx -q -batch -ex "disassemble 'helper.tl::helper/probe'" \
    --args "$WORK/debug" > "$WORK/disassembly.txt" 2>&1
return_pc=$(awk '/[[:space:]]ret[q]?[[:space:]]*$/ {print $1; exit}' "$WORK/disassembly.txt")
[ -n "$return_pc" ] || fail "could not find the fixture return instruction"
gdb -nx -q -batch -ex "break *$return_pc" -ex run -ex 'info args' \
    --args "$WORK/debug" > "$WORK/return.txt" 2>&1
grep -Fx 'a = <optimized out>' "$WORK/return.txt"

"$COMPILER" build "$FIXTURES/guards.tl" --debug --opt-level 0 -o "$WORK/guards"
llvm-dwarfdump --verify "$WORK/guards" > "$WORK/guards.verify" 2>&1 || {
    cat "$WORK/guards.verify"
    fail "guard fixture DWARF verification failed"
}
readelf --debug-dump=info "$WORK/guards" > "$WORK/guards.info"
awk '
    /Abbrev Number:/ { env = 0 }
    /DW_AT_name .*: __tl_env$/ { env = 1; names++ }
    env && /DW_AT_artificial/ { artificial++ }
    env && /DW_AT_location/ { located++ }
    END { exit !(names == 2 && artificial == 1 && located == 1) }
' "$WORK/guards.info" || fail "expected one artificial environment and one located source __tl_env parameter"
# The noncapturing lambda is entered through its unlabelled closure entry
# adapter, which forwards the argument registers and tail-jumps to it without
# touching %rsp. The lambda therefore sees main as its caller, and finishing it
# returns straight past main's indirect call.
gdb -nx -q -batch \
    -ex 'set backtrace past-main on' \
    -ex "break 'guards.tl::constant'" \
    -ex 'break __tl_lambda_main_0' \
    -ex 'break __tl_lambda_main_1' \
    -ex "break 'guards.tl::probe'" \
    -ex run -ex 'info args' \
    -ex continue -ex 'info args' \
    -ex continue -ex 'info args' -ex 'bt 3' \
    -ex finish -ex 'bt 2' \
    -ex continue -ex 'info args' -ex next -ex 'info args' \
    -ex continue \
    --args "$WORK/guards" > "$WORK/guards.txt" 2>&1
grep -Eq '^#1 .* main \(' "$WORK/guards.txt" || fail "lost main below the adapter-entered lambda"
grep -Eq '^#2 .* _tl_start \(' "$WORK/guards.txt" || fail "lost _tl_start below the adapter-entered lambda"
grep -Eq '^#0 .* main \(' "$WORK/guards.txt" || fail "the adapter-entered lambda did not return to main"
grep -Eq '^#1 .* _tl_start \(' "$WORK/guards.txt" || fail "lost _tl_start after the adapter-entered lambda returned"
grep -Fx '_unused = 712345' "$WORK/guards.txt"
grep -Fx 'delta = 10' "$WORK/guards.txt"
grep -Fx '__tl_env = <optimized out>' "$WORK/guards.txt"
grep -Fx '__tl_env = 44' "$WORK/guards.txt"
grep -Fx "data = {_0 = 17 '\\021'}" "$WORK/guards.txt"
grep -Fx 'out = <optimized out>' "$WORK/guards.txt"
grep -Fx 'mutable = <optimized out>' "$WORK/guards.txt"
grep -Fx 'keep = 33' "$WORK/guards.txt"
grep -E '^[0-9]+[[:space:]]+\(set! \(deref out\) copied\)' "$WORK/guards.txt"
grep -E '^[0-9]+[[:space:]]+\(set! mutable ' "$WORK/guards.txt"
[ "$(grep -cFx 'copied = 71' "$WORK/guards.txt")" -eq 2 ] || fail "GDB lost the copied scalar at the output store"
grep -F 'exited normally' "$WORK/guards.txt" >/dev/null

# A failed check aborts out of its function with a call. The formals of the
# aborting frame, some of them read only from their homes, must survive it.
"$COMPILER" build "$FIXTURES/frames.tl" --debug --opt-level 0 -o "$WORK/frames-0"
llvm-dwarfdump --verify "$WORK/frames-0" > "$WORK/frames.verify" 2>&1 || {
    cat "$WORK/frames.verify"
    fail "frame fixture DWARF verification failed"
}
# fail_with FILE MESSAGE: what the tool printed, then the failure.
fail_with() {
    sed 's/^/    /' "$1" >&2
    fail "$2"
}
# abort_formals STOP NAME ARGS BT-PATTERN VALUE...: stop in the abort handler and
# check NAME's frame in the backtrace, then each `info args` line there. The
# frame goes by its number: gdb 15 finds none for `frame function 'file::name'`.
abort_formals() {
    stop=$1 name=$2 run_args=$3 pattern=$4 out="$WORK/frames.$2"
    shift 4
    gdb -nx -q -batch -ex "break $stop" -ex run -ex bt --args "$WORK/frames-0" $run_args > "$out" 2>&1
    grep -Eq "^#[0-9]+ .*frames\.tl::$name \(.*$pattern" "$out" ||
        fail_with "$out" "backtrace of the aborting $name has no $pattern"
    grep -Eq '^#[0-9]+ .* main \(' "$out" || fail_with "$out" "lost main below the aborting $name"
    frame=$(sed -n "s/^#\([0-9][0-9]*\) .*frames\.tl::$name (.*/\1/p" "$out")
    gdb -nx -q -batch -ex "break $stop" -ex run -ex "frame $frame" -ex 'info args' \
        --args "$WORK/frames-0" $run_args > "$out.args" 2>&1
    for value; do
        grep -Fxq "$value" "$out.args" || fail_with "$out.args" "the aborting $name has no '$value' in frame $frame"
    done
}
abort_formals tl_oob_abort_at pick 1 'i=92, .*k=63' 'i = 92' 'k = 63'
abort_formals tl_div_abort_at divide '1 2' 'a=71, b=0' 'a = 71' 'b = 0'

# Each failed check of late reports its own line and formals there, and the line
# of its call in main.
line_of() {
    awk -v text="$1" 'index($0, text) { print NR; n++ } END { exit n != 1 }' "$FIXTURES/frames.tl" ||
        fail "frames.tl does not have one line with $1"
}
late_abort() {
    check_line=$(line_of "$3") call_line=$(line_of "late (& xs) $4 $5 $6")
    abort_formals "$1" late "$2" "i=$4, d=$5, n=$6\) at .*frames\.tl:$check_line\$" "i = $4" "d = $5" "n = $6"
    grep -Eq "^#[0-9]+ .* main \(\) at .*frames\.tl:$call_line\$" "$WORK/frames.late" ||
        fail_with "$WORK/frames.late" "main is not at line $call_line below late at line $check_line"
}
late_abort tl_oob_abort_at '1 2 3' '(array-ref xs i)]' 92 7 1
late_abort tl_div_abort_at '1 2 3 4' '(/ (+ a 9) d)]' 0 0 1
late_abort tl_shift_abort_at '1 2 3 4 5' '(shl b n)]' 0 7 64

check_abort_line() {
    line=$1
    shift
    out="$exe.$#.bt"
    gdb -nx -q -batch -ex 'catch syscall exit exit_group' -ex run -ex bt --args "$exe" "$@" > "$out" 2>&1
    grep -Eq "^tl: .*checks[.]tl:$line:[0-9]+: array index out of bounds" "$out" &&
        grep -Eq "^#[0-9]+ .* $frame [(].*[)] at .*checks[.]tl:$line$" "$out" ||
        fail_with "$out" "O$level $route expected the failing access at checks.tl:$line in $frame"
    if [ "$frame" != main ]; then
        grep -Eq '^#[0-9]+ .* main [(][)] at .*checks[.]tl:14$' "$out" ||
            fail_with "$out" "O$level $route lost the caller at checks.tl:14"
    fi
}
head -c 1048575 /dev/zero | tr '\000' '\n' > "$WORK/long.tl"
cat "$FIXTURES/checks.tl" >> "$WORK/long.tl"
for route in prebuilt source; do
    set --
    if [ "$route" = source ]; then set -- --no-prebuilt-stdlib; fi
    for level in 0 1 2 s; do
        exe="$WORK/checks-$route-$level"
        "$COMPILER" build "$FIXTURES/checks.tl" --debug --opt-level "$level" "$@" -o "$exe"
        case $level in
            0) frame='checks[.]tl::read-four' ;;
            1) frame=_tl_checks_read_four ;;
            2|s) frame=main ;;
        esac
        check_abort_line 6
        check_abort_line 8 1 2
        check_abort_line 7 1 2 3
        check_abort_line 5 1 2 3 4
        check_abort_line 5 1 2 3 4 5
        if [ "$level" = 2 ]; then
            awk '/^#[0-9]+ .* main [(][)] at .*checks[.]tl:5$/ { pc[++n] = $2 }
                 END { exit !(n == 2 && pc[1] == pc[2]) }' "$exe.4.bt" "$exe.5.bt" ||
                fail "O2 $route lost the shared abort stub for checks.tl:5"
        fi
    done
    exe="$WORK/long-$route"
    "$COMPILER" build "$WORK/long.tl" --debug --opt-level 2 "$@" -o "$exe"
    gdb -nx -q -batch -ex 'catch syscall exit exit_group' -ex run -ex bt --args "$exe" 1 2 3 > "$exe.bt" 2>&1
    grep -Eq '^#[0-9]+ .* main [(][)] at .*long[.]tl:1048582$' "$exe.bt" ||
        fail_with "$exe.bt" "$route lost the full line of the earlier check beyond the runtime line limit"
done

# The rows behind the body add no stops: when no check fails, each of its lines
# is one breakpoint location, hit once, and next visits them in order.
checks="$(line_of '(array-ref xs i)]') $(line_of '(/ (+ a 9) d)]') $(line_of '(shl b n)]')"
set --
for line in $checks; do set -- "$@" -ex "break frames.tl:$line"; done
gdb -nx -q -batch "$@" -ex run -ex continue -ex continue -ex continue \
    --args "$WORK/frames-0" 1 2 3 4 5 6 > "$WORK/frames.breaks" 2>&1
[ "$(sed -n 's/^Breakpoint [0-9]* at 0x.*, line \([0-9]*\)\.$/\1/p' "$WORK/frames.breaks" | xargs)" = "$checks" ] &&
    [ "$(sed -n 's/^\([0-9][0-9]*\)'"$(printf '\t')"'.*/\1/p' "$WORK/frames.breaks" | xargs)" = "$checks" ] &&
    grep -Eq '^\[Inferior 1 .* exited' "$WORK/frames.breaks" ||
    fail_with "$WORK/frames.breaks" "breakpoints on lines $checks of late are not hit once each"
set --
for line in $checks x x x x x x; do set -- "$@" -ex next; done
gdb -nx -q -batch -ex "break 'frames.tl::late'" -ex run "$@" \
    --args "$WORK/frames-0" 1 2 3 4 5 6 > "$WORK/frames.next" 2>&1
seen=$(awk -F '\t' -v checks=" $checks " '/^[0-9]+\t/ && index(checks, " " $1 " ") { print $1 }' "$WORK/frames.next" | xargs)
[ "$seen" = "$checks" ] || fail_with "$WORK/frames.next" "next stops at '$seen' of the checks '$checks' of late"

# A vector function spills vectors beside the homes of its formals. Both keep
# their values, at a call after the loop and where a check of the loop aborts.
# Every mode is built and verified, and runs where the CPU has it.
fixture=$FIXTURES/vectors.tl
read_line=$(awk '/\(array-ref a i\)/ { print NR; exit }' "$fixture")
call_line=$(awk '/\(report \(array-ref out 0\)/ { print NR; exit }' "$fixture")
[ -n "$read_line" ] && [ -n "$call_line" ] || fail "vectors.tl has no read of a or no call of report"
# vector_formals FILE STOP ARGS LINE N: stop at STOP and check blend's frame, by
# its number, and main below it.
vector_formals() {
    out=$1 run_args=$3
    gdb -nx -q -batch -ex "break $2" -ex run -ex bt --args "$exe" $run_args > "$out" 2>&1
    frame=$(sed -n 's/^#\([0-9][0-9]*\) .*vectors\.tl::blend (.*/\1/p' "$out")
    [ -n "$frame" ] || fail_with "$out" "$mode: no frame of blend"
    grep -Eq "^#$frame .*vectors\.tl::blend \(.*\) at .*vectors\.tl:$4\$" "$out" ||
        fail_with "$out" "$mode: blend is not at line $4"
    grep -Eq '^#[0-9]+ .* main \(' "$out" || fail_with "$out" "$mode: lost main below blend"
    gdb -nx -q -batch -ex "break $2" -ex run -ex "frame $frame" -ex 'info args' \
        --args "$exe" $run_args > "$out.args" 2>&1
    for value in "n = $5" 'gain = 3' '_ratio = 2.5' 'bias = 71'; do
        grep -Fxq "$value" "$out.args" || fail_with "$out.args" "$mode: blend has no '$value' in frame $frame"
    done
}
for mode in sse2 avx2 avx512; do
    exe="$WORK/vectors-$mode"
    "$COMPILER" build "$fixture" --debug --opt-level 0 --backend-mode "$mode" -o "$exe"
    llvm-dwarfdump --verify "$exe" > "$exe.verify" 2>&1 ||
        fail_with "$exe.verify" "$mode: DWARF verification of the vector fixture failed"
    objdump -d --no-show-raw-insn "$exe" > "$exe.dis"
    awk '
        /^[0-9a-f]+ </ { on = /<_tl_vectors_blend>/ }
        on && /[xyz]mm/ && /\(%rsp\)/ { spills++ }
        END { exit !(spills > 20) }
    ' "$exe.dis" || fail "$mode: blend spills no vectors"
    case $mode in avx2) isa=avx2 ;; avx512) isa=avx512dq ;; *) isa=sse2 ;; esac
    grep -qw "$isa" /proc/cpuinfo || { echo "vectors.tl $mode: built and verified, not run"; continue; }
    vector_formals "$exe.call" "'vectors.tl::report'" 1 "$call_line" 22
    grep -Eq '^#0 .*report \(x=91, y=71\)' "$exe.call" || fail_with "$exe.call" "$mode: wrong lane sum"
    vector_formals "$exe.abort" tl_oob_abort_at '1 2 3 4 5' "$read_line" 26
done

# At the ret of an empty body the entry CFA is back, so the caller shows. An
# optimized noop has no frame, skip keeps its own.
"$COMPILER" build "$FIXTURES/frames.tl" --debug --opt-level 2 -o "$WORK/frames-2"
for level in 0 2; do
    exe="$WORK/frames-$level"
    objdump -d --no-show-raw-insn "$exe" > "$exe.dis"
    for name in noop skip; do
        ret=$(awk -v name="<_tl_frames_$name>:" '
            $2 == name { on = 1 }
            on && $2 ~ /^push/ { framed = 1 }
            on && $2 ~ /^retq?$/ { print substr($1, 1, length($1) - 1), framed + 0; exit }
        ' "$exe.dis")
        case $level-$name in 0-noop | 2-skip) [ "${ret#* }" = 1 ] || fail_with "$exe.dis" "O$level $name has no frame" ;; esac
        gdb -nx -q -batch -ex "break *0x${ret% *}" -ex run -ex 'bt 2' "$exe" > "$exe.$name" 2>&1
        grep -Eq "^#0 .*$name" "$exe.$name" && grep -Eq '^#1 .* (_tl_)?main \(' "$exe.$name" ||
            fail_with "$exe.$name" "O$level backtrace at the ret of $name lost its caller"
    done
done

# Each epilogue frees the homes with its add: from the next instruction to the
# exit no location may list them, up to the add every located formal is there.
readelf --debug-dump=loc "$WORK/frames-0" > "$WORK/frames.locations"
awk '
    function pad(pc) { return substr("0000000000000000", 1, 16 - length(pc)) pc }
    function listed(pc, i) {
        for (i = 0; i < n; i++) if ("x" from[i] <= "x" pc && "x" pc < "x" to[i]) return 1
        return 0
    }
    NR == FNR {
        if (/DW_OP_fbreg/) { from[n + 0] = pad($2); to[n++] = pad($3) }
        next
    }
    /^[0-9a-f]+ </ { on = /<_tl_frames_(pick|divide|several)>/; freed = 0; name = $2 }
    on && $1 ~ /^[0-9a-f]+:$/ {
        pc = pad(substr($1, 1, length($1) - 1))
        if (freed && listed(pc)) { print name, pc, "still listed"; bad = 1 }
        if ($2 ~ /^addq?$/ && $3 ~ /,%rsp$/) {
            if (!listed(pc)) { print name, pc, "ended early"; bad = 1 }
            freed = 1
            ends++
        }
        if ($2 ~ /^retq?$/) {
            if (!freed) { print name, pc, "exits with no frame freed"; bad = 1 }
            freed = 0
            exits++
        }
    }
    END { print ends + 0, "freed frames,", exits + 0, "exits"; exit !(!bad && ends == 5 && exits == 5) }
' "$WORK/frames.locations" "$WORK/frames-0.dis" || fail_with "$WORK/frames.locations" "a home outlives its frame"

"$COMPILER" compile "$FIXTURES/structs.tl" --debug --verify-ir --opt-level 0 -o "$WORK/structs.s"
"$COMPILER" build "$FIXTURES/structs.tl" --debug --opt-level 0 -o "$WORK/structs"
sh scripts/verify-dwarf-struct-values.sh "$WORK"

# Full DWARF5 types (scalars, structs, tuples, enums via DW_TAG_variant_part,
# fixed arrays, String/&str/Slice views, Box/Ref, generic nominal instantiations)
# plus DW_TAG_variable and DW_TAG_lexical_block (nested let, shadowing, match
# arm bindings, lambda locals, set! mutation, and move invalidation).
"$COMPILER" build "$FIXTURES/locals.tl" --debug --opt-level 0 -o "$WORK/locals"
"$WORK/locals"
llvm-dwarfdump --verify "$WORK/locals" > "$WORK/locals.verify" 2>&1 ||
    fail_with "$WORK/locals.verify" "locals fixture DWARF verification failed"
readelf --debug-dump=info "$WORK/locals" > "$WORK/locals.info"
grep -F 'DW_TAG_variant_part' "$WORK/locals.info" >/dev/null || fail "locals missing DW_TAG_variant_part"
grep -F 'DW_TAG_array_type' "$WORK/locals.info" >/dev/null || fail "locals missing DW_TAG_array_type"
grep -F 'DW_TAG_lexical_block' "$WORK/locals.info" >/dev/null || fail "locals missing DW_TAG_lexical_block"
grep -F 'DW_TAG_variable' "$WORK/locals.info" >/dev/null || fail "locals missing DW_TAG_variable"
gdb -nx -q -batch \
    -ex 'break locals.tl:41' \
    -ex 'break locals.tl:45' \
    -ex 'break locals.tl:51' \
    -ex 'break locals.tl:53' \
    -ex 'break locals.tl:57' \
    -ex run \
    -ex 'printf "INNER_SHADOW=%lld\n", shadow' \
    -ex 'printf "POINT=%lld,%lld\n", p.x, p.y' \
    -ex 'printf "TUPLE=%u,%lld,%d\n", t._0, t._1, t._2' \
    -ex 'printf "ARR=%lld,%lld,%lld\n", arr[0], arr[1], arr[2]' \
    -ex 'printf "SLICE=%lld,%lld,%lld\n", sl.len, sl.data[0], sl.data[2]' \
    -ex 'printf "STR=%lld,%lld,%c\n", s.len, sr->len, sr->data[0]' \
    -ex 'printf "SHAPE=%lld,%lld,%lld\n", sh.tag, sh.Rect._0.x, sh.Rect._1.y' \
    -ex 'printf "EMPTY_TAG=%lld\n", empty.tag' \
    -ex "printf \"OPT_I=%lld,%lld\\n\", 'opt-i'.tag, 'opt-i'.Some._0" \
    -ex "printf \"OPT_B=%lld\\n\", 'opt-b'.tag" \
    -ex 'printf "TREE=%lld,%lld,%lld\n", tr.tag, tr.Branch._0->Leaf._0, tr.Branch._1->Leaf._0' \
    -ex 'printf "BOX_LIVE=%lld\n", *bx' \
    -ex continue \
    -ex 'printf "MATCH_RECT=%lld,%lld\n", a.x, b.y' \
    -ex continue \
    -ex 'printf "LAMBDA_LOCAL=%lld\n", doubled' \
    -ex continue \
    -ex 'printf "OUTER_SHADOW=%lld,%lld\n", shadow, *bx' \
    -ex continue \
    -ex 'printf "REASSIGNED=%lld\n", reassigned' \
    -ex 'info locals' \
    -ex continue \
    --args "$WORK/locals" > "$WORK/locals.gdb" 2>&1 ||
    fail_with "$WORK/locals.gdb" "GDB could not inspect locals fixture"
grep -Fx 'INNER_SHADOW=200' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong shadowed inner local"
grep -Fx 'POINT=10,20' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong struct local"
grep -Fx 'TUPLE=7,99,1' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong tuple local"
grep -Fx 'ARR=11,22,33' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong array local"
grep -Fx 'SLICE=3,11,33' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong slice view local"
grep -Fx 'STR=5,5,h' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong String/&str local"
grep -Fx 'SHAPE=1,1,4' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong enum variant_part local"
grep -Fx 'EMPTY_TAG=2' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong unit enum variant local"
grep -Fx 'OPT_I=1,42' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong generic Option<i64> local"
grep -Fx 'OPT_B=0' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong generic Option<bool> local"
grep -Fx 'TREE=1,5,6' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong recursive Tree local"
grep -Fx 'BOX_LIVE=777' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong Box local before move"
grep -Fx 'MATCH_RECT=1,4' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong match arm binding"
grep -Fx 'LAMBDA_LOCAL=18' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong lambda local"
grep -Fx 'OUTER_SHADOW=100,777' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong outer shadow or box before consume"
grep -Fx 'REASSIGNED=45' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "wrong set!-mutated local"
grep -Fx 'bx = <optimized out>' "$WORK/locals.gdb" || fail_with "$WORK/locals.gdb" "moved Box local must be unavailable"
grep -F 'exited normally' "$WORK/locals.gdb" >/dev/null || fail_with "$WORK/locals.gdb" "locals fixture did not exit cleanly"

"$COMPILER" build tools/dwarf-inventory/main.tl --stdlib-root src --stdlib-root stdlib -o "$WORK/dwarf-inventory"
for fixture in debug structs locals; do
    : > "$WORK/sections/sections.tsv"
    index=0
    for section in .debug_info .debug_abbrev .debug_line .debug_rnglists .debug_loclists; do
        index=$((index + 1))
        objcopy --dump-section "$section=$WORK/sections/$section.bin" "$WORK/$fixture" "$WORK/extracted"
        printf '%s\t%s\t%s\tno\t%s.bin\n' "$index" "$section" "$(wc -c < "$WORK/sections/$section.bin")" "$section" \
            >> "$WORK/sections/sections.tsv"
    done
    "$WORK/dwarf-inventory" "$WORK/sections" | tee "$WORK/$fixture.scanner.txt"
    grep -q '^units=1 ' "$WORK/$fixture.scanner.txt" || fail "TypeLisp DWARF scanner did not find one unit for $fixture"
done

for route in prebuilt source; do
    set --
    if [ "$route" = source ]; then set -- --no-prebuilt-stdlib; fi
    exe="$WORK/thread-$route"
    "$COMPILER" build tests/integration/fatal_backtrace_thread.tl --debug --opt-level 0 "$@" -o "$exe"
    gdb -nx -q -batch -ex 'break fatal_backtrace_thread.tl:6' -ex run -ex 'info args' -ex bt \
        -ex 'frame 2' -ex 'info line' "$exe" > "$exe.gdb" 2>&1
    grep -q '^value = 42$' "$exe.gdb" || fail_with "$exe.gdb" "lost worker argument"
    grep -q '^#0 .*backtrace-worker-leaf .*fatal_backtrace_thread.tl:6' "$exe.gdb" || fail_with "$exe.gdb" "lost leaf line"
    grep -q '^#1 .*backtrace-worker .*fatal_backtrace_thread.tl:10' "$exe.gdb" || fail_with "$exe.gdb" "lost caller line"
    grep -Eq '^#2 .*linux[-_]child[-_]main' "$exe.gdb" || fail_with "$exe.gdb" "lost stdlib thread frame"
done
grep -Eq '^Line [0-9]+ of ".*stdlib/thread.tl"' "$WORK/thread-source.gdb" ||
    fail_with "$WORK/thread-source.gdb" "forcing source did not restore thread source lines"
