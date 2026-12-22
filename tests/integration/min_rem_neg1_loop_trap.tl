(define (f [x : i8]) : i64
  (let
    [w : i64 2]
    (while (> w 0)
      (set! x (% x -1))
      (set! w (- w 1))))
  0)

(define (main) : i64
  (f -128))