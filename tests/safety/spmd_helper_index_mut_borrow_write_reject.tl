;: Passing &mut of a helper index parameter to a mutating helper is rejected before stale contiguous writes.
(define (bump [target : (&mut i64)]) : unit
  (set! (deref target) (+ (deref target) 1)))

(define (bad-borrow [k : i64] [out : (&mut (Array i64 4))]) : unit
  (begin
    (bump (&mut k))
    (set! (array-ref (deref out) k) 1)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-borrow i (&mut out)))
    0))