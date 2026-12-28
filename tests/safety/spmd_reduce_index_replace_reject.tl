;: spmd-reduce index binding is read-only under replace!.
(define (main) : i64
  (spmd-reduce sum ([i : i64 0 4]) 0 (replace! i 1)))