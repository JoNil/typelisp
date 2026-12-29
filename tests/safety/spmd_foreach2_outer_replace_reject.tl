;: Rank-2 foreach outer coordinate binding is read-only under replace!.
(define (main) : i64
  (begin
    (foreach
      ([y : i64 0 2] [x : i64 0 3])
      (begin
        (replace! y 1)
        unit))
    0))