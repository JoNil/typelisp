;: spmd-scan index binding is read-only under &mut borrow.
(define (bump [target : (&mut i64)]) : unit
  (set! (deref target) (+ (deref target) 1)))

(define (main) : i64
  (begin
    (spmd-scan sum ([i : i64 0 4] [acc : i64 0]) i (bump (&mut i)))
    0))