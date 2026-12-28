;; The counted-loop versioner (`counted_version`), one rule at a time: a loop it takes,
;; and the same loop with one change that must make it refuse. A refusal is tested on
;; the pass's own answer, because later passes and --verify-ir can hide a wrong one.
(import compiler_optimize as opt)
(import compiler_ir_types as ir)
(import compiler_ir_text as irt)
(import compiler_optimize_tests as ot)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define (versioned [func : (& ir.CompilerIrFunction)]) : ir.CompilerIrFunction
  (match func
    [(Function _ _ _ _ blocks _ _)
      (match (opt.opt-counted-version-function
        (&mut (opt.opt-clone-spans-empty))
        0
        (opt.opt-cfg-context-build-borrowed blocks)
        true
        (&mut (opt.opt-use-cache-new))
        (ir.clone-compiler-ir-function func))
        [(Result next _) next])]))

(define (has-block? [func : (& ir.CompilerIrFunction)] [label : String]) : bool
  (opt.opt-cfg-block-exists?
    (opt.opt-function-blocks func)
    (ir.compiler-ir-label (& label))))

(define (assert-valid [func : (& ir.CompilerIrFunction)]) : unit
  (match (opt.opt-verify-function func)
    [(Err msg) (test.assert-true false msg)]
    [(Ok) unit]))

;; The number of checks left in the copy, -1 when the loop is refused.
(define (copy-checks [text : String]) : i64
  (let
    [func (irt.func text)]
    [out (versioned (& func))]
    (if (has-block? (& out) "loop__bce_fast")
      (begin
        (assert-valid (& func))
        (assert-valid (& out))
        (ot.opt-bce-mask-block-checks
          (opt.opt-function-blocks (& out))
          "loop__bce_fast"))
      -1)))

;; `loop` runs i = %6 from SEED, checks INDEX against LENGTH after PRE, and goes round
;; by TAIL. ENTRY runs before it. Vars 20 and up are free for the pieces.
(define (one-loop
  [entry : String]
  [seed : String]
  [phis : String]
  [pre : String]
  [index : String]
  [length : String]
  [tail : String]) : i64
  (copy-checks
    (str_cat.str-cat
      "function @one(n=%0:i64, len=%1:i64, base=%2:i64, mem=%3:u64, other=%4:i64) -> i64 vars 40 {
       entry:
       "
      entry
      "
       jump loop
       loop:
       %6 = phi ["
      seed
      ", entry], [%7, loop] : i64
       "
      phis
      "
       "
      pre
      "
       bounds_check "
      index
      ", "
      length
      " message \"one_ok\"
       "
      tail
      "
       branch %8, loop, exit
       exit:
       return 0
       }")))

(define (plain-tail) : String
  "%7 = add %6, 1 : i64
   %8 = lt %7, %0 : i64")

(define (index-loop [pre : String] [index : String]) : i64
  (one-loop "" "0" "" pre index "%1" (plain-tail)))

(define (tail-loop [tail : String]) : i64
  (one-loop "" "0" "" "" "%6" "%1" tail))

(define (entry-loop
  [entry : String]
  [seed : String]
  [length : String]
  [limit : String]) : i64
  (one-loop
    entry
    seed
    ""
    ""
    "%6"
    length
    (str_cat.str-cat "%7 = add %6, 1 : i64
       %8 = lt %7, " limit " : i64")))

;; The branch leaves on true: the loop goes round while COMPARE is false.
(define (leaving-loop [compare : String]) : i64
  (copy-checks
    (str_cat.str-cat
      "function @leaving(n=%0:i64, len=%1:i64) -> i64 vars 12 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, loop] : i64
       bounds_check %6, %1 message \"leaving_ok\"
       %7 = add %6, 1 : i64
       %8 = "
      compare
      " %7, %0 : i64
       branch %8, exit, loop
       exit:
       return 0
       }")))

(define (takes [checks : i64] [what : String]) : unit
  (test.assert-i64-eq checks 0 what))

(define (keeps [checks : i64] [what : String]) : unit
  (test.assert-i64-eq checks 1 what))

(define (refuses [checks : i64] [what : String]) : unit
  (test.assert-i64-eq checks -1 what))

(test
  counted-version-takes
  (takes
    (entry-loop "%20 = mov %0 : i64
       %21 = lend %20 : i64" "0" "%1" "%20")
    "a lent limit")
  (takes
    (entry-loop "%20 = mov %1 : i64
       %21 = lend %20 : i64" "0" "%20" "%0")
    "a lent length")
  (takes (index-loop "" "%6") "the counter")
  (takes (index-loop "%20 = add %6, 5 : i64" "%20") "counter plus a literal")
  (takes (index-loop "%20 = sub %6, 5 : i64" "%20") "counter minus a literal")
  (takes (index-loop "%20 = add %2, %6 : i64" "%20") "base plus counter")
  (takes
    (index-loop
      "%20 = add %2, %6 : i64
       %21 = sub %20, 1 : i64
       bounds_check %21, %1 message \"two_ok\""
      "%20")
    "two offsets of one base")
  (takes
    (index-loop "%20 = cast %6 : i64 to u64
       %21 = mov %20 : u64" "%21")
    "copies and i64/u64 casts")
  (takes (entry-loop "" "%2" "%1" "%0") "any seed")
  (takes
    (entry-loop "%20 = load %3 : i64" "0" "%20" "%0")
    "a length loaded before"))

(test
  counted-version-counter-rules
  (refuses
    (tail-loop "%7 = sub %6, -1 : i64
       %8 = lt %7, %0 : i64")
    "subtraction instead of addition")
  (refuses
    (tail-loop "%7 = add %6, 1 : i64
       %8 = lt %7, %0 : bool")
    "a bool comparison type")
  (refuses
    (tail-loop
      "%7 = add %6, 1 : i64
       %20 = add %6, 1 : i64
       %8 = lt %20, %0 : i64")
    "an equivalent update that is not the backedge value")
  (refuses
    (tail-loop "%7 = add %6, 2 : i64
       %8 = lt %7, %0 : i64")
    "step two")
  (refuses
    (tail-loop "%7 = add %6, -1 : i64
       %8 = lt %7, %0 : i64")
    "step down")
  (refuses
    (tail-loop "%7 = add %6, 1 : i64
       %8 = le %7, %0 : i64")
    "an inclusive limit")
  (refuses
    (tail-loop "%7 = add %6, 1 : i64
       %8 = ne %7, %0 : i64")
    "a test for equality")
  (refuses
    (tail-loop "%7 = add %6, 1 : i64
       %8 = lt %7, %0 : u64")
    "an unsigned test")
  (refuses
    (tail-loop "%7 = add %6, 1 : i64
       %8 = lt %6, %0 : i64")
    "a test of this trip's counter")
  (refuses
    (tail-loop
      "%7 = add %6, 1 : i64
       %20 = add %7, %4 : i64
       %8 = lt %20, %0 : i64")
    "a test of another value"))

(test
  counted-version-branch-direction
  (takes (leaving-loop "ge") "leaves when next >= limit")
  (refuses (leaving-loop "lt") "leaves when next < limit"))

(test
  counted-version-operand-rules
  (refuses
    (tail-loop
      "%7 = add %6, 1 : i64
       %20 = load %3 : i64
       %8 = lt %7, %20 : i64")
    "a limit loaded in the loop")
  (refuses
    (one-loop "" "0" "" "%20 = load %3 : i64" "%6" "%20" (plain-tail))
    "a length loaded in the loop")
  (takes (entry-loop "" "0" "100" "100") "literals that fit")
  (refuses (entry-loop "" "0" "20" "100") "literals that never fit")
  ;; A global is read by its load alone: before the loop that is one value, and in
  ;; the loop a new one on every trip.
  (takes
    (entry-loop "%20 = load &@limit_cell : i64" "0" "%1" "%20")
    "a limit read from a global before the loop")
  (takes
    (entry-loop "%20 = load &@length_cell : i64" "0" "%20" "%0")
    "a length read from a global before the loop")
  (takes
    (entry-loop "%20 = load &@seed_cell : i64" "%20" "%1" "%0")
    "a seed read from a global before the loop")
  (refuses
    (tail-loop
      "%7 = add %6, 1 : i64
       %20 = load &@limit_cell : i64
       %8 = lt %7, %20 : i64")
    "a limit read from a global in the loop")
  (refuses
    (one-loop
      ""
      "0"
      ""
      "%20 = load &@length_cell : i64"
      "%6"
      "%20"
      (plain-tail))
    "a length read from a global in the loop")
  (refuses (entry-loop "" "0" "%1" "%30") "a limit that nothing defines")
  (refuses (entry-loop "" "0" "%30" "%0") "a length that nothing defines")
  (refuses (entry-loop "" "%30" "%1" "%0") "a seed that nothing defines")
  (refuses
    (index-loop "%20 = add %30, %6 : i64" "%20")
    "a base that nothing defines")
  (refuses
    (index-loop
      "%20 = cast %6 : i64 to i32
       %21 = cast %20 : i32 to i64"
      "%21")
    "an index cut to 32 bits")
  (refuses
    (entry-loop "%20 = mov %0 : i64
       %20 = mov %4 : i64" "0" "%1" "%20")
    "a limit with two definitions"))

(define (cursor [update : String]) : i64
  (cursor-from "0" "%2" update))

(define (cursor-from [seed : String] [from : String] [update : String]) : i64
  (one-loop
    ""
    seed
    (str_cat.str-cat "%10 = phi [" from ", entry], [%11, loop] : i64")
    update
    "%10"
    "%1"
    (plain-tail)))

(test
  counted-version-cursor-rules
  (takes (cursor "%11 = mov %10 : i64") "a cursor that stays")
  (takes (cursor "%11 = add %10, 1 : i64") "a cursor up by one")
  (refuses
    (cursor-from "%30" "%2" "%11 = add %10, 1 : i64")
    "a cursor beside a counter whose seed nothing defines")
  (refuses
    (cursor-from "0" "%30" "%11 = add %10, 1 : i64")
    "a cursor that starts from nothing")
  (refuses (cursor "%11 = add %10, 2 : i64") "a cursor up by two")
  (refuses
    (cursor "%20 = add %10, 1 : i64
       %11 = add %20, 1 : i64")
    "a cursor up by one twice")
  (refuses (cursor "%11 = sub %10, 1 : i64") "a cursor down")
  (refuses (cursor "%11 = add %10, %4 : i64") "a cursor up by a variable")
  (refuses (cursor "%11 = add %6, 1 : i64") "a cursor that takes the counter")
  (refuses (cursor "%11 = load %3 : i64") "a cursor that is loaded")
  (refuses
    (cursor "%11 = mov %10 : i64
       %11 = add %10, 2 : i64")
    "a cursor with two next values"))

;; A cursor moved in the arms of a branch: THEN and ELSE name its value on each side.
(define (branch-cursor [then-value : String] [else-value : String]) : i64
  (copy-checks
    (str_cat.str-cat
      "function @arms(n=%0:i64, len=%1:i64, mem=%2:u64, other=%3:i64) -> i64 vars 30 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, latch] : i64
       %10 = phi [%3, entry], [%11, latch] : i64
       bounds_check %10, %1 message \"arms_ok\"
       %12 = load %2 : i64
       %13 = lt %12, %3 : i64
       branch %13, then, else
       then:
       %20 = add %10, 1 : i64
       %21 = add %20, 1 : i64
       %22 = sub %10, 1 : i64
       jump latch
       else:
       %23 = add %10, 1 : i64
       jump latch
       latch:
       %11 = phi ["
      then-value
      ", then], ["
      else-value
      ", else] : i64
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       return 0
       }")))

(test
  counted-version-cursor-every-path
  (takes (branch-cursor "%20" "%10") "one arm raises it")
  (takes (branch-cursor "%20" "%23") "both arms raise it")
  (refuses (branch-cursor "%21" "%10") "one arm raises it twice")
  (refuses (branch-cursor "%22" "%23") "one arm lowers it")
  (refuses (branch-cursor "%20" "%6") "one arm takes another phi")
  (refuses (branch-cursor "0" "%23") "one arm resets it"))

(test
  counted-version-literal-overflow
  (takes
    (index-loop
      "%20 = add %6, 9223372036854775807 : i64
       bounds_check %6, %1 message \"low_ok\""
      "%20")
    "the widest span that fits")
  (refuses
    (index-loop
      "%20 = add %6, 9223372036854775807 : i64
       %21 = sub %6, 1 : i64
       bounds_check %21, %1 message \"low_ok\""
      "%20")
    "kmax - kmin overflows")
  (refuses
    (index-loop
      "%20 = add %6, 9223372036854775807 : i64
       %21 = add %20, 1 : i64"
      "%21")
    "a sum of literals overflows")
  (refuses
    (one-loop
      ""
      "9223372036854775807"
      ""
      "%20 = add %6, 1 : i64"
      "%20"
      "%1"
      (plain-tail))
    "seed + kmin overflows")
  (refuses
    (index-loop "%20 = add %2, %6 : i64
       %21 = add %20, %4 : i64" "%21")
    "two bases"))

(test
  counted-version-body-rules
  (keeps
    (index-loop
      "%20 = load %3 : i64
       bounds_check %20, %1 message \"data_ok\""
      "%6")
    "a loaded index keeps its check in the copy")
  (keeps
    (index-loop
      "%20 = load %3 : i64
       bounds_check %6, %20 message \"moving_ok\""
      "%6")
    "a loaded length keeps its check in the copy")
  (refuses (index-loop "%20 = call touch(%6) : i64" "%6") "a call")
  (refuses
    (index-loop "store @limit_cell, %6 : i64" "%6")
    "a store to a global")
  (refuses
    (copy-checks
      "function @escape(n=%0:i64, len=%1:i64) -> i64 vars 12 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, loop] : i64
       bounds_check %6, %1 message \"escape_ok\"
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       %9 = add %7, 1 : i64
       return %9
       }")
    "a value read after the loop without an exit phi")
  (refuses
    (copy-checks
      "function @few(len=%1:i64) -> i64 vars 12 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, loop] : i64
       bounds_check %6, %1 message \"few_ok\"
       %7 = add %6, 1 : i64
       %8 = lt %7, 1 : i64
       branch %8, loop, exit
       exit:
       return 0
       }")
    "too few trips to pay for the guard"))

;; The limit comes from one arm only, so it does not dominate the preheader.
(test
  counted-version-dominance
  (refuses
    (copy-checks
      "function @arm(n=%0:i64, len=%1:i64, mem=%2:u64) -> i64 vars 12 {
       entry:
       %3 = lt %0, 5 : i64
       branch %3, loads, before
       loads:
       %4 = load %2 : i64
       jump before
       before:
       jump loop
       loop:
       %6 = phi [0, before], [%7, loop] : i64
       bounds_check %6, %4 message \"arm_ok\"
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       return 0
       }")
    "a length loaded on one path"))

;; A phi of a global can later become a read of the cell (#12510). KEPT is what the
;; outer loop carries round: itself, or itself through copies.
(define (kept-global [input : String]) : i64
  (copy-checks
    (str_cat.str-cat
      "function @kept(n=%0:i64, len=%1:i64, m=%2:i64) -> i64 vars 24 {
       entry:
       %3 = load &@limit_cell : i64
       %4 = load %1 : i64
       jump outer
       outer:
       %5 = phi ["
      input
      ", entry], [%5, after] : i64
       %9 = phi [0, entry], [%10, after] : i64
       jump before
       before:
       jump loop
       loop:
       %6 = phi [0, before], [%7, loop] : i64
       bounds_check %6, %1 message \"kept_ok\"
       %7 = add %6, 1 : i64
       %8 = lt %7, %5 : i64
       branch %8, loop, after
       after:
       %10 = add %9, 1 : i64
       %11 = lt %10, %2 : i64
       branch %11, outer, exit
       exit:
       return 0
       }")))

(test
  counted-version-phi-of-global
  (takes (kept-global "%4") "a phi of a loaded value")
  (takes (kept-global "%3") "a phi of a value loaded from a global"))

;; The outer header is also the preheader, and the inner loop leaves straight to it.
(test
  counted-version-exit-to-preheader
  (refuses
    (copy-checks
      "function @again(n=%0:i64, len=%1:i64, m=%2:i64) -> i64 vars 16 {
       entry:
       jump before
       before:
       %3 = phi [0, entry], [%4, latch] : i64
       %4 = add %3, 1 : i64
       jump loop
       loop:
       %6 = phi [%3, before], [%7, latch] : i64
       bounds_check %6, %1 message \"again_ok\"
       %9 = lt %4, %2 : i64
       branch %9, latch, exit
       latch:
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, before
       exit:
       return %3
       }")
    "an exit to the preheader"))

;; A later pass can merge the guard into the block above it. The copy that is left must
;; keep the slow loop from getting a second one under the same labels.
(test
  counted-version-once
  (let
    [func
      (irt.func
        "function @once(n=%0:i64, len=%1:i64) -> i64 vars 24 {
         entry:
         %2 = le %0, %1 : u64
         branch %2, loop__bce_fast, before
         loop__bce_fast:
         %10 = phi [0, entry], [%11, loop__bce_fast] : i64
         %11 = add %10, 1 : i64
         %12 = lt %11, %0 : i64
         branch %12, loop__bce_fast, exit
         before:
         jump loop
         loop:
         %6 = phi [0, before], [%7, loop] : i64
         bounds_check %6, %1 message \"once_ok\"
         %7 = add %6, 1 : i64
         %8 = lt %7, %0 : i64
         branch %8, loop, exit
         exit:
         return 0
         }")]
    (assert-valid (& func))
    (test.assert-true
      (not (has-block? (& (versioned (& func))) "loop__bce_guard"))
      "the slow loop is left alone")))

(define (labels-of [text : String] [first : String] [second : String]) : i64
  (let
    [func (irt.func text)]
    [out (versioned (& func))]
    (assert-valid (& func))
    (assert-valid (& out))
    (+
      (if (has-block? (& out) first)
        10
        0)
      (if (has-block? (& out) second)
        1
        0))))

;; The inner loop gets a copy and the outer one does not: two plans over the same blocks
;; would each undo the other.
(test
  counted-version-inner-loop-only
  (test.assert-i64-eq
    (labels-of
      "function @nest(n=%0:i64, len=%1:i64) -> i64 vars 16 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, after] : i64
       bounds_check %6, %1 message \"outer_ok\"
       jump before
       before:
       jump inner
       inner:
       %10 = phi [0, before], [%11, inner] : i64
       bounds_check %10, %1 message \"inner_ok\"
       %11 = add %10, 1 : i64
       %12 = lt %11, %0 : i64
       branch %12, inner, after
       after:
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       return 0
       }"
      "loop__bce_fast"
      "inner__bce_fast")
    1
    "only the inner loop is copied"))

;; The latch goes back to the header or into the middle of the body, so the test bounds
;; the trips through the header and not the ones round the middle.
(test
  counted-version-latch-stays-inside
  (refuses
    (copy-checks
      "function @tangle(n=%0:i64, len=%1:i64, mem=%2:u64) -> i64 vars 16 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, latch] : i64
       bounds_check %6, %1 message \"tangle_ok\"
       %9 = load %2 : i64
       %10 = lt %9, 5 : i64
       branch %10, middle, latch
       middle:
       %11 = load %2 : i64
       %12 = lt %11, 3 : i64
       branch %12, latch, exit
       latch:
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, middle
       exit:
       return 0
       }")
    "a latch that does not leave the loop"))

(test
  counted-version-switch
  (refuses
    (copy-checks
      "function @choose(n=%0:i64, len=%1:i64, mem=%2:u64) -> i64 vars 16 {
       entry:
       jump loop
       loop:
       %6 = phi [0, entry], [%7, latch] : i64
       bounds_check %6, %1 message \"choose_ok\"
       %9 = load %2 : i64
       switch %9 base 0 [0:one, 1:latch] default latch : i64
       one:
       jump latch
       latch:
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       return 0
       }")
    "a switch in the body"))

(test
  counted-version-guard-left
  (test.assert-i64-eq
    (labels-of
      "function @left(n=%0:i64, len=%1:i64) -> i64 vars 16 {
       entry:
       %2 = lt %0, 5 : i64
       branch %2, loop__bce_guard, before
       loop__bce_guard:
       jump exit
       before:
       jump loop
       loop:
       %6 = phi [0, before], [%7, loop] : i64
       bounds_check %6, %1 message \"left_ok\"
       %7 = add %6, 1 : i64
       %8 = lt %7, %0 : i64
       branch %8, loop, exit
       exit:
       return 0
       }"
      "loop__bce_guard"
      "loop__bce_fast")
    10
    "a guard of an earlier round is enough to leave the loop alone"))