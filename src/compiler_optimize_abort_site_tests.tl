;; compiler_optimize_abort_site_tests.tl - `--verify-ir` refuses an instruction
;; that may abort and has no source position, and accepts one that cannot.
(import compiler_ast_types as ast)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define (opt-site-verify [text : String] [spans : (& ir.CompilerSourceSpans)]) : String
  (match (irt.blocks text)
    [(Array blocks)
      (opt.opt-verify-abort-sites
        (ir.compiler-ir-test-symbol "abort_site")
        (& blocks)
        spans)]))

;; The report for one instruction that has no site.
(define (opt-site-refused [instr : (& str)]) : bool
  (string.eq
    (opt-site-verify
      (str_cat.str-cat "entry:\n  " instr "\n  return 0")
      (& (ir.compiler-source-spans-empty)))
    "optimizer verify: function `abort_site`, block `entry`, instruction 0: an abort has no source position"))

(test
  abort-site-missing
  (test.assert-true
    (opt-site-refused "bounds_check %1, 4 message \"index out of bounds\"")
    "a bounds check without a site")
  (test.assert-true
    (opt-site-refused "%9 = div %1, %2 : i64")
    "a division by a value without a site")
  (test.assert-true
    (opt-site-refused "%9 = mod %1, %2 : i32")
    "a remainder by a value without a site")
  (test.assert-true
    (opt-site-refused "%9 = shl %1, %2 : i64")
    "a shift by a value without a site"))

(test
  abort-site-present
  (let
    [divide : ir.CompilerIrInstr (irt.instr "%9 = div %1, %2 : i64")]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-instr
        (ir.compiler-source-spans-empty)
        (ir.compiler-ir-symbol-typed-id
          (ir.compiler-ir-test-symbol "abort_site"))
        (& divide)
        (ast.ast-source-span 1 2 3 4))]
    (test.assert-true
      (string.eq
        (opt-site-verify
          "entry:\n  %9 = div %1, %2 : i64\n  return %9"
          (& spans))
        "")
      "a division with its site")))

(test
  abort-site-no-abort
  (test.assert-true
    (string.eq
      (opt-site-verify
        "entry:
         %3 = div %1, 10 : i64
         %4 = shl %1, 63 : i64
         %5 = bit_and %2, 63 : i64
         %6 = shr %1, %5 : i64
         return %6"
        (& (ir.compiler-source-spans-empty)))
      "")
    "a valid literal and a masked count cannot abort")
  (test.assert-true
    (string.contains
      (&
        (opt-site-verify
          "entry:
           %5 = bit_and %2, 64 : i64
           %6 = shr %1, %5 : i64
           return %6"
          (& (ir.compiler-source-spans-empty))))
      "instruction 1")
    "a mask that is too wide does not hold the count"))