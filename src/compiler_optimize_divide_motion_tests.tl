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