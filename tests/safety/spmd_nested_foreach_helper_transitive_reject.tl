;: #8505: transitive helper (a -> b -> foreach) called with varying arg from foreach is rejected.
(define (helper-b [out : (&mut (Slice i64))] [bias : i64] [n : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) (+ bias j))))

(define (helper-a [out : (&mut (Slice i64))] [bias : i64] [n : i64]) : unit
  (helper-b out (+ bias 1) n))

(define (fill [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (helper-a out i n)))

(define (main) : i64
  0)