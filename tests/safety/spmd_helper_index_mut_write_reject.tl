;: Mutating a helper index parameter via set! clears its contiguous destination-index role.
(define (bad-write [k : i64] [out : (&mut (Array i64 4))]) : unit
  (begin
    (set! k (+ k 1))
    (set! (array-ref (deref out) k) 1)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-write i (&mut out)))
    0))