;; compiler_optimize_divide_motion_tests.tl - No mover takes a division above
;; what makes it safe.
;;
;; A division by a value may be safe only below a guard, and the instruction
;; does not say so. Each pass that hoists, speculates or runs an operator once
;; therefore refuses every division by a value, and admits one by a literal,
;; which cannot fault anywhere. One test for each pass, so that a pass that
;; starts to trust a guard fails its own.
(import compiler_ast_types as ast)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define opt-motion-representations : ir.CompilerIrRepresentationIndex
  (ir.compiler-ir-representation-index-empty))

;; ASK answers "this pass may move INSTR".
(define (opt-motion-rule-holds? [ask : (-> (& ir.CompilerIrInstr) bool)]) : bool
  (and
    (not (ask (& (irt.instr "%9 = div %1, %2 : i64"))))
    (not (ask (& (irt.instr "%9 = mod %1, %2 : i64"))))
    (not (ask (& (irt.instr "%9 = div %1, %2 : u8"))))
    (not (ask (& (irt.instr "%9 = div %1, 0 : i64"))))
    (not (ask (& (irt.instr "%9 = div %1, -1 : i64"))))
    ;; At the width of the type these divisors are 0 and -1.
    (not (ask (& (irt.instr "%9 = div %1, 256 : u8"))))
    (not (ask (& (irt.instr "%9 = mod %1, 255 : i8"))))
    (ask (& (irt.instr "%9 = div %1, 10 : i64")))
    (ask (& (irt.instr "%9 = mod %1, -7 : i32")))
    (ask (& (irt.instr "%9 = div %1, 2 : u8")))))

(test
  divide-motion-loop-rotation-guard
  (test.assert-true
    (opt-motion-rule-holds? opt.opt-loop-rotation-guard-instr?)
    "rotation copies a header guard above the loop"))

(test
  divide-motion-licm-header-prefix
  (test.assert-true
    (opt-motion-rule-holds? opt.opt-licm-header-check-prefix-safe?)
    "a header prefix with a possible fault is not pure"))

(test
  divide-motion-licm-seed
  (test.assert-true
    (opt-motion-rule-holds?
      (lambda ([instr : (& ir.CompilerIrInstr)]) : bool
        (opt.opt-licm-seed-instr? true (& (opt.opt-used-array-new 16)) instr)))
    "a division by a value never starts a hoist"))

(test
  divide-motion-phi-pre
  (test.assert-true
    (opt-motion-rule-holds? opt.opt-phi-pre-fault-none?)
    "a load may not cross a possible fault on its way to an edge"))

(test
  divide-motion-flag-exit
  (test.assert-true
    (opt-motion-rule-holds? opt.opt-flag-exit-pure-instr?)
    "a skipped path may not contain a possible fault"))

(test
  divide-motion-dce
  (test.assert-true
    (opt-motion-rule-holds? opt.opt-dce-retires-unused?)
    "an unused division by a value keeps its fault"))

(test
  divide-motion-loop-call
  (test.assert-true
    (opt-motion-rule-holds?
      (lambda ([instr : (& ir.CompilerIrInstr)]) : bool
        (match instr
          [(BinOp _ op _ rhs ty)
            (opt.opt-loop-call-binop-ok? (& op) (& rhs) ty)]
          [_ false])))
    "a body that runs once may not contain a possible fault"))

(test
  divide-motion-bounds-pair
  (test.assert-true
    (opt-motion-rule-holds?
      (lambda ([instr : (& ir.CompilerIrInstr)]) : bool
        (not (opt.opt-bce-mb-pair-barrier? instr))))
    "bounds checks do not merge across a possible fault"))

;; Sinking refuses every division: it never pays there.
(test
  divide-motion-successor-sink
  (test.assert-true
    (and
      (not (opt.opt-successor-sink-binop? (& (Div))))
      (not (opt.opt-successor-sink-binop? (& (Mod))))
      (opt.opt-successor-sink-binop? (& (Add))))
    "a division is not sunk into a successor"))

;; The loop's divide runs only below `%2 != 0`, and its operands never change.
(define (opt-motion-licm-text [divide : String]) : String
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        (str_cat.str-cat
          "entry:
             jump loop
           loop:
             %3 = phi [0, entry], [%6, latch] : i64
             %4 = phi [0, entry], [%8, latch] : i64
             branch %0, divide, latch
           divide:
             "
          divide
          "
             %7 = add %4, %5 : i64
             jump latch
           latch:
             %8 = phi [%4, loop], [%7, divide] : i64
             %6 = add %3, 1 : i64
             %9 = lt %6, 100 : i64
             branch %9, loop, exit
           exit:
             return %8"))]
    [func : ir.CompilerIrFunction
      (Function
        (ir.compiler-ir-test-symbol "divide_motion")
        (irt.params "guard=%0:bool, a=%1:i64, b=%2:i64")
        (I64)
        16
        (ir.clone-compiler-ir-block-list (& blocks))
        Ordinary
        false)]
    (match (opt.opt-licm-function-with-context-result-and-direct-call-clean
      (ast.ast-node-pool-reader-type-segment-bases)
      (& (opt.opt-cfg-context-build blocks))
      false
      (& (opt.opt-sym-map-empty))
      (& (opt.opt-sym-map-empty))
      (& (opt.opt-global-cell-summary-empty))
      false
      (&mut (opt.opt-use-cache-new))
      (& func)
      (& opt-motion-representations))
      [(Result next _)
        (irt.blocks-text (opt.opt-function-take-blocks! (&mut next)))])))

(test
  divide-motion-licm-candidate
  (test.assert-true
    (string.contains
      (& (opt-motion-licm-text "%5 = div %1, %2 : i64"))
      "divide:\n  %5 = div %1, %2 : i64")
    "a guarded division by an invariant value stays below its guard")
  (test.assert-true
    (string.contains
      (& (opt-motion-licm-text "%5 = div %1, 10 : i64"))
      "entry:\n  %5 = div %1, 10 : i64")
    "a division by a safe literal hoists"))

;; --- the final slot and its checks ------------------------------------------
;; `head` stands above the guard `b > 0`, `body` below it.
(define (opt-motion-guarded [name : (& str)] [head : (& str)] [body : (& str)]) : ir.CompilerIrProgram
  (irt.program
    (str_cat.str-cat
      "function @"
      name
      "(a=%0:i64, b=%1:i64) -> i64 vars 5 {
       entry:
         %4 = mov 0 : i64
"
      head
      "
         %2 = gt %1, 0 : i64
         branch %2, body, done
       body:
"
      body
      "
         return %3
       done:
         return %4
       dead:
         return 1
       }")))

(define (opt-motion-functions [program : ir.CompilerIrProgram]) : ir.CompilerIrFunctionSeq
  (match program
    [(Program _ functions _ _) functions]))

;; What the check of the finished marks reports, or "".
(define (opt-motion-recheck
  [level : i64]
  [name : (& str)]
  [head : (& str)]
  [body : (& str)]) : String
  (let
    [functions (opt-motion-functions (opt-motion-guarded name head body))]
    (opt.opt-rewrite-ice-capture! true)
    (opt.opt-verify-divide-marks!
      (ast.ast-node-pool-reader-type-segment-bases)
      level
      (& (opt.opt-sym-map-empty))
      (& functions))
    (let
      [report : String (opt.opt-rewrite-ice-last)]
      (opt.opt-rewrite-ice-capture! false)
      report)))

(test
  divide-marks-are-proven-again
  (let
    [marked "%3 = safe_div %0, %1 : i64"]
    [want "is a divide marked as proven that the ranges do not prove"]
    (test.assert-true
      (string.eq (& (opt-motion-recheck 2 "f" "" marked)) "")
      "a mark below its guard holds")
    (test.assert-true
      (string.eq (& (opt-motion-recheck 2 "f" "" "%3 = div %0, %1 : i64")) "")
      "a divide without a mark is not asked about")
    (test.assert-true
      (string.contains (& (opt-motion-recheck 2 "f" marked "")) want)
      "a mark above its guard is refused")
    (test.assert-true
      (string.contains (& (opt-motion-recheck 1 "f" "" marked)) want)
      "a level without the final slot has no mark")
    (test.assert-true
      (string.eq (& (opt-motion-recheck 2 "f__ipa_pack" marked "")) "")
      "a clone of argument packing is checked before the packing")))

;; Whether a pass runs hangs on the gate and the commit check, so only the
;; verifier that asserts knows the rule. The unreachable block makes both ask
;; the context form.
(test
  divide-marks-above-the-final-slot-are-refused
  (let
    [functions
      (opt-motion-functions
        (opt-motion-guarded "f" "" "%3 = safe_mod %0, %1 : i64"))]
    [func (ir.compiler-ir-function-seq-borrow (& functions) 0)]
    [context : opt.OptCfgContext
      (opt.opt-cfg-context-build (opt.opt-function-blocks func))]
    (match (opt.opt-verify-function func)
      [(Ok) (test.assert-true false "the verifier accepts a mark")]
      [(Err reason)
        (test.assert-true
          (string.contains (& reason) "above the final slot")
          "the verifier names the rule")])
    (test.assert-true
      (opt.opt-verify-entry? "test" func (& context))
      "the gate does not ask")
    (test.assert-true
      (opt.opt-verify-ok?
        (& (opt.opt-function-commit-verify "test" func (& context) false)))
      "the commit check does not ask")
    (test.assert-true
      (opt.opt-verify-ok? (& (opt.opt-verify-final-function func)))
      "the finished function may hold a mark")))

;; The whole pipeline: `-O2` marks a proven divide and nothing else, `-O1` never.
(define (opt-motion-optimized [level : i64] [body : (& str)]) : String
  (match (opt.optimize-program-with-spans-and-level
    (& (opt-motion-guarded "main" "" body))
    (ir.compiler-source-spans-empty)
    level)
    [(opt.CompilerOptimizedProgram.Program program _)
      (irt.program-text program)]))

(define (opt-motion-final-slot-ok? [op : String]) : bool
  (let
    [marked (str_cat.str-cat " = safe_" (& op) " ")]
    [divide (str_cat.str-cat "%3 = " (& op) " ")]
    [proven (str_cat.str-cat (& divide) "%0, %1 : i64")]
    [other (str_cat.str-cat (& divide) "%1, %0 : i64")]
    [literal (str_cat.str-cat (& divide) "%0, 7 : i64")]
    (and
      (string.contains (& (opt-motion-optimized 2 (& proven))) (& marked))
      ;; -O1 has no final slot.
      (not (string.contains (& (opt-motion-optimized 1 (& proven))) (& marked)))
      ;; The guard says nothing about this divisor.
      (not (string.contains (& (opt-motion-optimized 2 (& other))) (& marked)))
      ;; A literal needs no mark.
      (not
        (string.contains (& (opt-motion-optimized 2 (& literal))) (& marked))))))

(test
  divide-marks-come-from-the-final-slot
  (test.assert-true (opt-motion-final-slot-ok? "div") "div")
  (test.assert-true (opt-motion-final-slot-ok? "mod") "mod"))

(define (opt-motion-final-text [blocks : ir.CompilerIrBlockList]) : String
  (irt.blocks-text
    (opt.opt-divide-proofs-blocks
      (ast.ast-node-pool-reader-type-segment-bases)
      false
      (& (irt.params "a=%0:i64, b=%1:i64"))
      8
      (& (opt.opt-sym-map-empty))
      0
      blocks)))

;; What the final slot leaves of a divide below a guard. The divisor `%1` is an
;; i64, as `fold` leaves it when it drops a narrowing cast.
(define (opt-motion-narrow [guard : (& str)] [divide : (& str)]) : String
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        (str_cat.str-cat
          "entry:
             %2 = "
          guard
          "
             branch %2, body, done
           body:
             %3 = "
          divide
          "
             return %3
           done:
             return 0"))]
    (opt-motion-final-text blocks)))

(define (opt-motion-narrow-marked? [guard : (& str)] [divide : (& str)]) : bool
  (string.contains (& (opt-motion-narrow guard divide)) "= safe_"))

(test
  divide-marks-use-a-guard-of-the-same-width
  (test.assert-true
    (and
      (opt-motion-narrow-marked? "gt %1, 0 : i32" "mod %0, %1 : i32")
      (opt-motion-narrow-marked? "lt 0, %1 : i16" "div %0, %1 : i16")
      (opt-motion-narrow-marked? "lt %1, -1 : i8" "div %0, %1 : i8")
      (opt-motion-narrow-marked? "ne %1, 0 : u32" "mod %0, %1 : u32")
      (opt-motion-narrow-marked? "gt %1, 9 : u8" "div %0, %1 : u8"))
    "the guard and the divide read the same low bits")
  (test.assert-true
    (not
      (or
        (opt-motion-narrow-marked? "gt %1, 0 : i32" "mod %0, %1 : i64")
        (opt-motion-narrow-marked? "ne %1, 0 : u32" "mod %0, %1 : u64")
        (opt-motion-narrow-marked? "gt %1, 0 : i32" "mod %0, %1 : i16")
        (opt-motion-narrow-marked? "gt %1, 0 : i64" "mod %0, %1 : i32")
        (opt-motion-narrow-marked? "ne %1, 0 : u64" "mod %0, %1 : u32")))
    "a guard of another width proves nothing")
  (test.assert-true
    (not
      (or
        ;; The divisor may still be -1.
        (opt-motion-narrow-marked? "ne %1, 0 : i32" "mod %0, %1 : i32")
        (opt-motion-narrow-marked? "lt %1, 0 : i32" "mod %0, %1 : i32")
        ;; It may still be 0.
        (opt-motion-narrow-marked? "ge %1, 0 : i32" "mod %0, %1 : i32")
        (opt-motion-narrow-marked? "ne %1, 7 : u32" "mod %0, %1 : u32")
        ;; The guard reads the dividend.
        (opt-motion-narrow-marked? "gt %0, 0 : i32" "mod %0, %1 : i32")))
    "a guard that leaves 0 or -1 proves nothing"))

;; A u32 loop such as gcd's: its first divisor is the low half of `%1`.
(define (opt-motion-narrow-loop-marked? [guard : (& str)]) : bool
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        (str_cat.str-cat
          "entry:
             %2 = "
          guard
          "
             branch %2, loop, done
           loop:
             %3 = phi [%0, entry], [%4, loop] : u32
             %4 = phi [%1, entry], [%5, loop] : u32
             %5 = mod %3, %4 : u32
             %6 = ne %5, 0 : u32
             branch %6, loop, done
           done:
             return 0"))]
    (string.contains (& (opt-motion-final-text blocks)) "%5 = safe_mod")))

(test
  divide-marks-use-a-guard-of-the-same-width-through-a-loop
  (test.assert-true
    (opt-motion-narrow-loop-marked? "ne %1, 0 : u32")
    "the first divisor's low half is not 0")
  (test.assert-true
    (not
      (or
        (opt-motion-narrow-loop-marked? "ne %1, 0 : u64")
        (opt-motion-narrow-loop-marked? "ne %1, 0 : u16")
        (opt-motion-narrow-loop-marked? "ne %0, 0 : u32")))
    "a guard of another width or value proves nothing"))

;; A signed narrow loop (i32/i16/i8) such as `gcd`: the first divisor is a
;; wider value read at `ty`, so the entry guard must exclude both 0 and -1.
(define (opt-motion-signed-narrow-loop-marked?
  [ty : (& str)]
  [entry-guard : (& str)]
  [back-guard : (& str)]
  [op : (& str)]) : bool
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        (str_cat.str-cat
          "entry:
             %2 = "
          entry-guard
          "
             branch %2, loop, done
           loop:
             %3 = phi [%0, entry], [%4, loop] : "
          ty
          "
             %4 = phi [%1, entry], [%5, loop] : "
          ty
          "
             %5 = "
          op
          " %3, %4 : "
          ty
          "
             %6 = "
          back-guard
          "
             branch %6, loop, done
           done:
             return 0"))]
    (string.contains (& (opt-motion-final-text blocks)) "%5 = safe_")))

(test
  divide-marks-signed-narrow-loop-excludes-zero-and-neg-one
  (test.assert-true
    (and
      (opt-motion-signed-narrow-loop-marked?
        "i32"
        "gt %1, 0 : i32"
        "gt %5, 0 : i32"
        "mod")
      (opt-motion-signed-narrow-loop-marked?
        "i32"
        "ge %1, 1 : i32"
        "ge %5, 1 : i32"
        "div")
      (opt-motion-signed-narrow-loop-marked?
        "i32"
        "lt %1, -1 : i32"
        "lt %5, -1 : i32"
        "mod")
      (opt-motion-signed-narrow-loop-marked?
        "i32"
        "le %1, -2 : i32"
        "le %5, -2 : i32"
        "div")
      (opt-motion-signed-narrow-loop-marked?
        "i16"
        "gt %1, 0 : i16"
        "gt %5, 0 : i16"
        "mod")
      (opt-motion-signed-narrow-loop-marked?
        "i8"
        "lt %1, -1 : i8"
        "lt %5, -1 : i8"
        "div"))
    "signed narrow loops with divisor > 0 or < -1 prove SafeDiv/SafeMod")
  (test.assert-true
    (not
      (or
        ;; `!= 0` and `< 0` still admit `-1` (INT_MIN / -1 must trap).
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "ne %1, 0 : i32"
          "ne %5, 0 : i32"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "lt %1, 0 : i32"
          "lt %5, 0 : i32"
          "div")
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "lt %1, 0 : i32"
          "lt %5, 0 : i32"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i16"
          "lt %1, 0 : i16"
          "lt %5, 0 : i16"
          "div")
        (opt-motion-signed-narrow-loop-marked?
          "i8"
          "lt %1, 0 : i8"
          "lt %5, 0 : i8"
          "div")
        ;; `>= 0` still admits `0`.
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "ge %1, 0 : i32"
          "ge %5, 0 : i32"
          "mod")
        ;; Wrong width or wrong operand proves nothing.
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "gt %1, 0 : i64"
          "gt %5, 0 : i32"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "gt %1, 0 : i16"
          "gt %5, 0 : i32"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "gt %0, 0 : i32"
          "gt %5, 0 : i32"
          "mod")))
    "signed narrow loops that still admit 0 or -1 must keep the trap guard")
  ;; Impossible boundary compares (`> INT_MAX` / `< INT_MIN` at width w)
  ;; must not wrap around in signed arithmetic or mark an unsafe fallback.
  (test.assert-true
    (not
      (or
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "gt %1, 2147483647 : i32"
          "ne %5, 0 : i32"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i32"
          "lt %1, -2147483648 : i32"
          "ne %5, 0 : i32"
          "div")
        (opt-motion-signed-narrow-loop-marked?
          "i16"
          "gt %1, 32767 : i16"
          "ne %5, 0 : i16"
          "div")
        (opt-motion-signed-narrow-loop-marked?
          "i16"
          "lt %1, -32768 : i16"
          "ne %5, 0 : i16"
          "mod")
        (opt-motion-signed-narrow-loop-marked?
          "i8"
          "gt %1, 127 : i8"
          "ne %5, 0 : i8"
          "div")
        (opt-motion-signed-narrow-loop-marked?
          "i8"
          "lt %1, -128 : i8"
          "ne %5, 0 : i8"
          "mod")))
    "impossible signed boundary compares stay well-behaved without wraparound"))