;: spmd-scan index binding is read-only under replace!.
(define (main) : i64
  (begin
    (spmd-scan
      sum
      ([i : i64 0 4] [acc : i64 0])
      i
      (begin
        (replace! i 1)
        unit))
    0))