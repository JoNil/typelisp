;: Rank-1 foreach index binding is read-only under set!.
(define (main) : i64
  (begin
    (foreach ([i : i64 0 4]) (set! i 1))
    0))