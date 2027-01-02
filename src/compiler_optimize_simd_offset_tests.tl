;; compiler_optimize_simd_offset_tests.tl - A gang loop that reads elements next to
;; its counter is unrolled with every offset as a literal from one pointer per array.
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import compiler_optimize_tests as fixture)

;; A gang loop over `i` that also loads OFFSET elements from `i`, with EXTRA in its body.
(define (opt-simd-offset-test-body [offset : (& str)] [extra : (& str)]) : ir.CompilerIrInstrSeq
  (let
    [input
      (irt.func
        (str_cat.str-cat
          "function @near(n=%0:i64, src=%1:i64, out=%2:i64) -> unit vars 13 {
entry:
  %3 = mov 0 : i64
  %4 = add %3, 2 : i64
  %5 = le %4, %0 : i64
  branch %5, body, exit
body:
  %6 = vector_load %1, %3 lanes 2 : i64
  %7 = add %3, "
          offset
          " : i64
  %8 = vector_load %1, %7 lanes 2 : i64
"
          extra
          "  %9 = vector_add %6, %8 lanes 2 : i64
  vector_store %2, %3, %9 lanes 2 : i64
  %3 = mov %4 : i64
  %4 = add %3, 2 : i64
  %5 = le %4, %0 : i64
  branch %5, body, exit
exit:
  return
}"))]
    (test.assert-true
      (opt.opt-verify-ok? (& (opt.opt-verify-final-function input)))
      "neighbour loop passes IR verification")
    (let
      [out
        (opt.opt-unroll-function
          (ast.ast-node-pool-reader-type-segment-bases)
          (& input)
          (& fixture.opt-test-representations))]
      (test.assert-true
        (opt.opt-verify-ok? (& (opt.opt-verify-final-function out)))
        "neighbour loop passes IR verification after unrolling")
      (fixture.opt-unroll-done-test-instrs
        (opt.opt-function-blocks out)
        "body__unroll_body"))))

;; Copy C must load elements 2C and 2C + K from one pointer and store element 2C.
(define (opt-simd-offset-test-check
  [body : (& ir.CompilerIrInstrSeq)]
  [k : i64]) : unit
  (let
    [copies : i64 0]
    [loads : i64 0]
    [geps : i64 0]
    (for [i (iterator.range 0 (ir.compiler-ir-instr-seq-count body))]
      (match (ir.compiler-ir-instr-seq-borrow body i)
        [(Gep _ _ _ _) (+= geps 1)]
        [(VectorLoad _ _ (I64 index) _ _)
          (test.assert-true
            (=
              index
              (+
                (* 2 copies)
                (if (= loads 0)
                  0
                  k)))
            "a load takes its offset as a literal")
          (+= loads 1)]
        [(VectorLoad _ _ _ _ _)
          (test.assert-true false "a load kept a computed index")]
        [(VectorStore store)
          (test.assert-true
            (match (& store.index)
              [(I64 index) (and (= index (* 2 copies)) (= loads 2))]
              [_ false])
            "a copy stores after both of its loads")
          (set! loads 0)
          (+= copies 1)]
        [_ unit]))
    (test.assert-true (> copies 1) "the loop is unrolled")
    (test.assert-true (= geps 2) "one pointer per array")))

(test
  simd-unroll-folds-neighbour-offsets
  (opt-simd-offset-test-check (& (opt-simd-offset-test-body "1" "")) 1)
  (opt-simd-offset-test-check (& (opt-simd-offset-test-body "-3" "")) (- 0 3))
  (opt-simd-offset-test-check
    (& (opt-simd-offset-test-body "268434432" ""))
    268434432)
  (opt-simd-offset-test-check
    (& (opt-simd-offset-test-body "-268434432" ""))
    (- 0 268434432)))

(define (opt-simd-offset-test-refused? [offset : (& str)] [extra : (& str)]) : bool
  (let
    [body (opt-simd-offset-test-body offset extra)]
    (= (ir.compiler-ir-instr-seq-count (& body)) 0)))

(test
  simd-unroll-refuses-other-counter-uses
  (test.assert-true
    (opt-simd-offset-test-refused? "268434433" "")
    "one above the largest offset")
  (test.assert-true
    (opt-simd-offset-test-refused? "-268434433" "")
    "one below the smallest offset")
  (test.assert-true
    (opt-simd-offset-test-refused? "1" "  %10 = add %7, 1 : i64\n")
    "an offset from an offset")
  (test.assert-true
    (opt-simd-offset-test-refused? "1" "  %10 = splat %7 lanes 2 : i64\n")
    "an offset used as a value")
  (test.assert-true
    (opt-simd-offset-test-refused?
      "1"
      "  vector_store %2, %7, %7 lanes 2 : i64\n")
    "an offset stored as a value"))