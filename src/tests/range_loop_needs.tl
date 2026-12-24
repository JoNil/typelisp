;; The range pass solves a loop phi by simulating only the values its back-edge
;; inputs depend on. Each row's loop bounds the phi %2 through one kind of
;; dependency: leaving that kind out of the closure keeps the row's check.
(import compiler_optimize as opt)
(import compiler_ir_types as ir)
(import compiler_opt_range as opt_range)
(import compiler_ir_text as irt)
(import compiler_ast_types as ast)
(import stdlib.str_cat_runtime as cat)
(import stdlib.test)

;; A loop that checks `%2 < bound` through %10, as the pass keeps a check on a
;; header phi itself, then runs `body` up to `latch`. %0 and %1 are unbounded; %3 is
;; true in the body, which the header's branch on it enters.
(define (needs-loop [back : String] [body : String] [bound : String]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @needs(x=%0:i64, y=%1:i64, go=%3:bool) -> i64 vars 16 {
     entry:
     jump header
     header:
     %2 = phi [0, entry], ["
      back
      ", latch] : i64
     %10 = add %2, 0 : i64
     bounds_check %10, "
      bound
      " message \"needs\"
     branch %3, body, exit
     body:\n"
      body
      "\nexit:
     return %2
     }")))

;; The bounds checks left after the range pass.
(define (needs-checks [func : ir.CompilerIrFunction]) : i64
  (test.assert-true
    (opt.opt-verify-ok? (& (opt.opt-verify-function (& func))))
    "the loop verifies")
  (match func
    [(Function _ params _ frame blocks _ _)
      (let
        [_addr-taken : unit
          (opt.opt-function-addr-taken-install! frame (& blocks))]
        [ctx : opt.OptCfgContext (opt.opt-cfg-context-build (& blocks))]
        (match (opt.opt-cvp-range-blocks-with-context
          (ast.ast-node-pool-reader-type-segment-bases)
          (&mut ctx)
          (& params)
          frame
          (& (opt.opt-sym-map-empty))
          blocks)
          [(opt_range.Result out _)
            (opt.opt-count-bounds-blocks
              (ir.compiler-ir-block-list-view (& out)))]))]))

(define (needs-solved!
  [back : String]
  [body : String]
  [bound : String]
  [what : String]) : unit
  (test.assert-i64-eq (needs-checks (needs-loop back body bound)) 0 what))

(test
  range-loop-needs-back-edge-input
  (needs-solved!
    "%4"
    "%4 = bit_and %0, 7 : i64
     jump latch
     latch:
     jump header"
    "8"
    "the input's own definition"))

(test
  range-loop-needs-operands
  (needs-solved!
    "%7"
    "%4 = bit_and %0, 7 : i64
     %5 = cast %4 : i64 to u64
     %6 = mov %5 : u64
     %7 = cast %6 : u64 to i64
     jump latch
     latch:
     jump header"
    "8"
    "cast and mov sources")
  (needs-solved!
    "%6"
    "%4 = bit_and %0, 7 : i64
     %5 = bit_and %1, 7 : i64
     %6 = add %4, %5 : i64
     jump latch
     latch:
     jump header"
    "15"
    "both operands of an add")
  (needs-solved!
    "%6"
    "%4 = bit_and %0, 7 : i64
     %5 = bit_not %4 : i64
     %6 = neg %5 : i64
     jump latch
     latch:
     jump header"
    "9"
    "a unary operand"))

;; %8 is defined under `0 <= %0 < %4`. The condition lies too far above both phi
;; inputs for their edges, so only the entry edge of %8's block names it.
(test
  range-loop-needs-branch-condition
  (needs-solved!
    "%9"
    "%4 = bit_and %1, 7 : i64
     %5 = cast %0 : i64 to u64
     %6 = cast %4 : i64 to u64
     %7 = lt %5, %6 : u64
     branch %7, small, other
     other:
     jump fourth
     fourth:
     jump latch
     small:
     %8 = add %0, 1 : i64
     jump second
     second:
     jump third
     third:
     jump latch
     latch:
     %9 = phi [0, fourth], [%8, third] : i64
     jump header"
    "8"
    "the condition above a needed value's block"))

;; %0 is bounded only by a branch that leaves the loop.
(test
  range-loop-needs-back-edge-chain
  (needs-solved!
    "%0"
    "%4 = bit_and %1, 7 : i64
     %5 = cast %0 : i64 to u64
     %6 = cast %4 : i64 to u64
     %7 = lt %5, %6 : u64
     branch %7, second, exit
     second:
     jump third
     third:
     jump latch
     latch:
     jump header"
    "7"
    "a condition up the latch's chain")
  (needs-solved!
    "%0"
    "jump latch
     latch:
     %4 = bit_and %1, 7 : i64
     %5 = cast %0 : i64 to u64
     %6 = cast %4 : i64 to u64
     %7 = lt %5, %6 : u64
     branch %7, header, exit"
    "7"
    "the latch's own condition"))

(test
  range-loop-needs-inner-phi
  (needs-solved!
    "%6"
    "%11 = lt %0, %1 : i64
     branch %11, left, right
     left:
     %4 = bit_and %0, 7 : i64
     jump latch
     right:
     %5 = bit_and %1, 3 : i64
     jump latch
     latch:
     %6 = phi [%4, left], [%5, right] : i64
     jump header"
    "8"
    "the inputs of a phi inside the loop")
  (needs-solved!
    "%8"
    "%4 = bit_and %1, 7 : i64
     %5 = cast %0 : i64 to u64
     %6 = cast %4 : i64 to u64
     %7 = lt %5, %6 : u64
     branch %7, small, latch
     small:
     jump latch
     latch:
     %8 = phi [0, body], [%0, small] : i64
     jump header"
    "7"
    "the condition on an inner phi's input edge"))

(test
  range-loop-needs-select
  (needs-solved!
    "%6"
    "%4 = bit_and %0, 7 : i64
     %5 = bit_and %1, 3 : i64
     %11 = lt %0, %1 : i64
     %6 = select %11, %4, %5 lanes 0 : i64
     jump latch
     latch:
     jump header"
    "8"
    "both arms of a select")
  (needs-solved!
    "%6"
    "%4 = bit_and %0, 7 : i64
     %5 = lt %4, 8 : i64
     %6 = select %5, %4, %1 lanes 0 : i64
     jump latch
     latch:
     jump header"
    "8"
    "the mask of a select"))

;; The first round sees %2 = 0 and so %5 = 1. A later round that still read those
;; values would call [0, 1] stable and drop a check that %2 = 2 must fail.
(test
  range-loop-needs-no-value-of-an-earlier-round
  (test.assert-i64-eq
    (needs-checks
      (needs-loop
        "%5"
        "%4 = mov %2 : i64
         %5 = add %4, 1 : i64
         jump latch
         latch:
         jump header"
        "2"))
    1
    "a growing phi keeps its check"))

;; What the branch into `small` says must not reach `latch`, which `body` enters
;; too. There %0 is unbounded again, and %13 can be false.
(test
  range-loop-needs-undo-branch-facts
  (test.assert-i64-eq
    (needs-checks
      (needs-loop
        "%11"
        "%4 = cast %0 : i64 to u64
         %5 = lt %4, 8 : u64
         branch %5, small, latch
         small:
         %8 = add %0, 0 : i64
         jump latch
         latch:
         %9 = phi [0, body], [%8, small] : i64
         %11 = add %9, %0 : i64
         jump header"
        "15"))
    1
    "the range of a value")
  (test.assert-i64-eq
    (needs-checks
      (needs-loop
        "%12"
        "%4 = lt %0, %1 : i64
         branch %4, small, latch
         small:
         %8 = bit_and %0, 3 : i64
         jump latch
         latch:
         %9 = phi [0, body], [%8, small] : i64
         %13 = lt %0, %1 : i64
         %12 = select %13, %9, 7 lanes 0 : i64
         jump header"
        "5"))
    1
    "the order of two values"))