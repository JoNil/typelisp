;: Rank-2 foreach outer coordinate binding is read-only under &mut borrow.
(define (bump [target : (&mut i64)]) : unit
  (set! (deref target) (+ (deref target) 1)))

(define (main) : i64
  (begin
    (foreach ([y : i64 0 2] [x : i64 0 3]) (bump (&mut y)))
    0))