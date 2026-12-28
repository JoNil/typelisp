;: Passing an SPMD loop index or lane binding by value to a helper allows mutating the helper's parameter.
(define (step [k : i64]) : i64
  (set! k (+ k 1))
  k)

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    [comp : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [active-sum : i64 0]
    (foreach ([i : i64 0 4]) (set! (array-ref out i) (step i)))
    (spmd-compact
      ([i : i64 0 4] [slot : i64 0])
      true
      (set! (array-ref comp slot) (+ (step i) (step slot))))
    (foreach
      ([i : i64 0 4])
      (foreach-active
        [lane : i64]
        (set! active-sum (+ active-sum (- (step lane) lane)))))
    (let
      [s1 : i64
        (+
          (+ (array-ref out 0) (array-ref out 1))
          (+ (array-ref out 2) (array-ref out 3)))]
      [s2 : i64
        (+
          (+ (array-ref comp 0) (array-ref comp 1))
          (+ (array-ref comp 2) (array-ref comp 3)))]
      ;; s1 = 1+2+3+4 = 10, s2 = 2+4+6+8 = 20, active-sum = 4
      (if (and (= s1 10) (= s2 20) (= active-sum 4))
        42
        1))))