(import stdlib.iterator)

(define (main) : i64
  (let
    [s : i64 0]
    (for [a.b (iterator.range 0 3)]
      (+= s 1))
    s))