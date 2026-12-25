;: spmd-scan index binding is read-only under ptr-addr-of.
(define (main) : i64
  (begin
    (spmd-scan
      sum
      ([i : i64 0 4] [acc : i64 0])
      i
      (unsafe
        (ptr-write! (ptr-addr-of i) 1)))
    0))