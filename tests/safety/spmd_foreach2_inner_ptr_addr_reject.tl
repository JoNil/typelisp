;: Rank-2 foreach inner coordinate binding is read-only under ptr-addr-of.
(define (main) : i64
  (begin
    (foreach
      ([y : i64 0 2] [x : i64 0 3])
      (unsafe
        (ptr-write! (ptr-addr-of x) 1)))
    0))