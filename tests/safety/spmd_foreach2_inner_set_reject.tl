;: Rank-2 foreach inner coordinate binding is read-only under set!.
(define (main) : i64
  (begin
    (foreach ([y : i64 0 2] [x : i64 0 3]) (set! x 1))
    0))