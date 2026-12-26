;: #8505: direct helper containing foreach called with varying arg from foreach is rejected.
(define (inner-fill [out : (&mut (Slice i64))] [bias : i64] [n : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) (+ bias j))))

(define (fill [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (inner-fill out i n)))

(define (main) : i64
  0)