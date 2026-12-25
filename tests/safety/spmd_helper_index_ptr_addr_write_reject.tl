;: Taking ptr-addr-of a helper index parameter clears its contiguous destination-index role.
(define (bad-ptr [k : i64] [out : (&mut (Array i64 4))]) : unit
  (begin
    (unsafe
      (ptr-write! (ptr-addr-of k) 0))
    (set! (array-ref (deref out) k) 1)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-ptr i (&mut out)))
    0))