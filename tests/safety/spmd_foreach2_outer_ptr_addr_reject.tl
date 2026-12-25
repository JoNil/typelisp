;: Rank-2 foreach outer coordinate binding is read-only under ptr-addr-of.
(define (main) : i64
  (begin
    (foreach
      ([y : i64 0 2] [x : i64 0 3])
      (unsafe
        (ptr-write! (ptr-addr-of y) 1)))
    0))