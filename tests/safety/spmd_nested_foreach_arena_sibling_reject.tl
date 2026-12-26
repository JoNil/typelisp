;: #8505: former nested-index-then-arena form is rejected as nested foreach.
(define (nested-index-then-arena [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (begin
      (foreach ([j : i64 0 n]) (set! (array-ref out j) j))
      (with-arena j (set! (array-ref out i) i)))))

(define (main) : i64
  0)