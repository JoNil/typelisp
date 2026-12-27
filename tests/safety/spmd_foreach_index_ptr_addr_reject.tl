;: Rank-1 foreach index binding is read-only under ptr-addr-of.
(define (main) : i64
  (begin
    (foreach
      ([i : i64 0 4])
      (unsafe
        (ptr-write! (ptr-addr-of i) 1)))
    0))