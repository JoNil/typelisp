(define (main) : i64
  (let
    [xs : (Array i64 3) (array 1 2 3)]
    [s : i64 0]
    (for [x (& xs)]
      [a.b (& xs)]
      (+= s 1))
    s))