;; An indirect C call that passes a struct by value on the stack: copying it
;; must not overwrite the spilled call target (#11731).
;; C side: benchmarks/c_abi_indirect_memory_stack_arg/baseline.c.
(defstruct S
  (:repr c)
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(unsafe
  (extern target (:symbol "tl_cabi_indirect_memory_ptr") : (CFunc
    non-null
    (-> i64 i64 i64 i64 i64 i64 i64 S i64))))

(define (call
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [s : S])
  (:cold) : i64
  (+
    1
    ((unsafe
        target)
      a
      b
      c
      d
      e
      f
      0
      s)))

(define (main) : i64
  (call 1 2 3 4 5 20 (S 1 2 3 4 5)))