;; #8505: a helper containing foreach remains legal when called from an ordered
;; spmd-scan body (with varying or uniform arguments).
(define (fill-varying [out : (&mut (Slice i64))] [n : i64] [value : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) (+ value j))))

(define (fill-uniform [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) (+ j 10))))

(define (main) : i64
  (let
    [xs : (Array i64 4) (make-array i64 4)]
    [a : (Array i64 4) (make-array i64 4)]
    [b : (Array i64 4) (make-array i64 4)]
    (set! (array-ref xs 0) 1)
    (set! (array-ref xs 1) 2)
    (set! (array-ref xs 2) 3)
    (set! (array-ref xs 3) 4)
    (spmd-scan
      sum
      ([i : i64 0 4] [prefix : i64 0])
      (array-ref xs i)
      (begin
        (fill-varying (&mut a) 4 prefix)
        (fill-uniform (&mut b) 4)))
    ;; Final prefix is 1+2+3+4 = 10, so a[3] = 13, a[0] = 10, b[3] = 13, b[0] = 10.
    ;; 13 + 10 + 13 + 6 = 42.
    (if (and (= (array-ref a 3) 13) (= (array-ref b 3) 13))
      (+ (+ (array-ref a 3) (array-ref a 0)) (+ (array-ref b 3) 6))
      1)))