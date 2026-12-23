(define n : i64
  0)

(define (main) : i64
  (let
    [x : i64 2]
    [y : i64 1]
    [_z : i64 0]
    (while (> x 0)
      (+= n x)
      (when (> n 4) (set! x y) (set! y -1) (continue))
      (set! x y)
      (set! y 0))
    n))