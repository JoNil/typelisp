;: #8505: rank-2 foreach nested inside rank-1 foreach is rejected.
(define (fill [out : (&mut (Slice i64))] [h : i64] [w : i64]) : unit
  (foreach
    ([i : i64 0 h])
    (foreach
      ([y : i64 0 h] [x : i64 0 w])
      (set! (array-ref out (+ (* y w) x)) (+ i x)))))

(define (main) : i64
  0)