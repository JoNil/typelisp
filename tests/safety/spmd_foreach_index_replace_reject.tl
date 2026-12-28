;: Rank-1 foreach index binding is read-only under replace!.
(define (main) : i64
  (begin
    (foreach
      ([i : i64 0 4])
      (begin
        (replace! i 1)
        unit))
    0))