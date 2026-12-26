;: #8505: rank-1 foreach nested inside rank-2 foreach is rejected.
(define (fill [out : (&mut (Slice i64))] [h : i64] [w : i64]) : unit
  (foreach
    ([y : i64 0 h] [x : i64 0 w])
    (foreach ([k : i64 0 w]) (set! (array-ref out k) (+ y (+ x k))))))

(define (main) : i64
  0)