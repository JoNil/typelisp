;; compiler_regalloc_folded_address_tests.tl - Weights of the second allocation
;; of a function that spills, where addresses fold into their accesses.
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_regalloc as reg)

;; A loop that loads and stores through `%4 = gep %1, %3`, with AFTER following STORE.
(define (folded-address-test-func
  [store : (& str)]
  [after : (& str)]
  [last : (& str)]) : ir.CompilerIrFunction
  (irt.func
    (str_cat.str-cat
      "function @fold(n=%0:i64, a=%1:i64) -> i64 vars 12 {
entry:
  jump body
body:
  %3 = phi [0, entry], [%7, body] : i64
  %4 = gep %1, %3 : i64
  %5 = load %4 : i64
  %6 = add %5, 1 : i64
"
      store
      after
      "  %8 = lt %7, %0 : i64
  branch %8, body, exit
exit:
  return "
      last
      "
}")))

;; Its weights; a mention in the loop weighs 2.
(define (folded-address-test-weights [after : (& str)] [last : (& str)]) : (__tl_dyn-array
    i64)
  (let
    [func (folded-address-test-func "  store_ptr %4, %6 : i64\n" after last)]
    [info (reg.compiler-reg-function-spill-weights-folding (& func) true)]
    info.raw))

;; Is a second allocation worth making when only SPILLED has no register?
(define (folded-address-test-second? [store : (& str)] [spilled : i64]) : bool
  (let
    [func (folded-address-test-func store "  %7 = add %3, 1 : i64\n" "%5")]
    [table (reg.compiler-reg-assignment-table-make 12)]
    (for [v (iterator.range 0 12)]
      (set!
        table
        (reg.compiler-reg-assignment-table-insert
          table
          v
          (if (= v spilled)
            (reg.CompilerRegLocation.Spill 0)
            (reg.CompilerRegLocation.Register v)))))
    (match func
      [(Function _ _ _ _ blocks _ _)
        (reg.compiler-reg-idle-loop-address? (& blocks) table)])))

(test
  folded-address-weight-goes-to-base-and-index
  (let
    [w (folded-address-test-weights "  %7 = add %3, 1 : i64\n" "%5")]
    (test.assert-i64-eq (array-ref w 4) 1 "the address needs no register")
    (test.assert-i64-eq
      (array-ref w 1)
      6
      "one gep and two accesses read the base")
    (test.assert-i64-eq
      (array-ref w 3)
      10
      "phi, gep, two accesses and the step mention the index")))

(test
  computed-address-keeps-its-weight
  (let
    [value (folded-address-test-weights "  %7 = add %4, 1 : i64\n" "%5")]
    [outside (folded-address-test-weights "  %7 = add %3, 1 : i64\n" "%4")]
    [index (folded-address-test-weights "  %7 = add %5, 1 : i64\n" "%5")]
    [base
      (folded-address-test-weights
        "  %7 = add %3, 1 : i64\n  %1 = add %1, 8 : i64\n"
        "%5")]
    (test.assert-i64-eq
      (array-ref value 4)
      8
      "the loop reads the address as a value")
    (test.assert-i64-eq
      (array-ref outside 4)
      7
      "a later block reads the address")
    (test.assert-i64-eq
      (array-ref index 4)
      6
      "the index is dead before the last access")
    (test.assert-i64-eq (array-ref base 4) 6 "the loop moves the base")))

(test
  second-allocation-needs-an-idle-address-and-a-spill
  (let
    [store "  store_ptr %4, %6 : i64\n"]
    (test.assert-true
      (folded-address-test-second? store 0)
      "the loop reloads its bound while the address holds a register")
    (test.assert-false
      (folded-address-test-second? store -1)
      "nothing is spilled")
    (test.assert-false
      (folded-address-test-second? store 1)
      "without its base in a register the address does not fold")
    (test.assert-false
      (folded-address-test-second? store 4)
      "the address holds no register")
    (test.assert-false
      (folded-address-test-second? "" 0)
      "an address of one access weighs no more than its base")
    (test.assert-true
      (folded-address-test-second?
        "  %9 = shl %6, 3 : i64\n  store_ptr %4, %9 : i64\n"
        0)
      "a shift by a literal leaves the address foldable")
    (test.assert-false
      (folded-address-test-second?
        "  %9 = shl %6, %5 : i64\n  store_ptr %4, %9 : i64\n"
        0)
      "the backend forms an address that lives past a shift by a variable")
    (test.assert-false
      (folded-address-test-second?
        "  %9 = div %6, %5 : i64\n  store_ptr %4, %9 : i64\n"
        0)
      "nor past a division")))