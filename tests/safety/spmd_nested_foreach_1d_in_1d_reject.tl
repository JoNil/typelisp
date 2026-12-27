;: #8505: direct rank-1 foreach nested inside rank-1 foreach is rejected.
(define (fill [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (foreach ([j : i64 0 n]) (set! (array-ref out j) (+ i j)))))

(define (main) : i64
  0)