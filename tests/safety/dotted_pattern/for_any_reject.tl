(define (main) : i64
  (let
    [xs : (Array i64 3) (array 1 2 3)]
    (if (any? [a.b (& xs)]
      true)
      1
      0)))