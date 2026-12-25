;: #8505: transitive helper (a -> b -> foreach) called with uniform args from foreach is rejected.
(define (helper-b [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) j)))

(define (helper-a [out : (&mut (Slice i64))] [n : i64]) : unit
  (helper-b out n))

(define (fill [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (helper-a out n)))

(define (main) : i64
  0)