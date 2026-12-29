;; A variadic C call's stack arguments are sized by the types of the values
;; passed. They must stay below the caller's own slots, which still hold `k`,
;; `sum` and `m` (#11719).
;; C side: benchmarks/c_abi_variadic_stack_args/baseline.c.
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(unsafe
  (extern (fold [count : i64] ...) : i64 (:symbol "tl_cabi_variadic_fold")))

(define (note [k : i64])
  (:cold) : i64
  (io.print "{}\n" k)
  k)

(define (caller [f : f64] [k : i64] [p : Pair] [_g : f64] [m : i64] [h : f64])
  (:cold) : i64
  (let
    [a : f64 (+ f h)]
    [_b : f64 (+ a f)]
    [sum : i64 (+ 7 k)]
    [both : i64 (+ p.y p.x)]
    [folded : i64
      (unsafe
        (fold 3 p.y both p.x f p.x m 7))]
    (note folded)
    (note k)
    (note sum)
    (note m)
    (note 7)
    (note sum)
    both))

(define (main) : i64
  (note (caller 10.5 51 (Pair 32 42) 13.5 54 15.5))
  0)