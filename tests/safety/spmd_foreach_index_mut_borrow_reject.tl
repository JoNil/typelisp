;: Rank-1 foreach index binding is read-only under &mut borrow.
(define (bump [target : (&mut i64)]) : unit
  (set! (deref target) (+ (deref target) 1)))

(define (main) : i64
  (begin
    (foreach ([i : i64 0 4]) (bump (&mut i)))
    0))