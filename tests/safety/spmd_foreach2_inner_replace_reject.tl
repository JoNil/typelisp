;: Rank-2 foreach inner coordinate binding is read-only under replace!.
(define (main) : i64
  (begin
    (foreach
      ([y : i64 0 2] [x : i64 0 3])
      (begin
        (replace! x 1)
        unit))
    0))