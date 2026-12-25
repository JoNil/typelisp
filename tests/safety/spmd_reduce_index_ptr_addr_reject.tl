;: spmd-reduce index binding is read-only under ptr-addr-of.
(define (main) : i64
  (unsafe
    (spmd-reduce
      sum
      ([i : i64 0 4])
      0
      (let
        [_ : (MutPtr i64) (ptr-addr-of i)]
        i))))