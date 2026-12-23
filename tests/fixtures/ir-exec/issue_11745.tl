(import stdlib.io)

(define (g [x : i64] [y : i64]) : unit
  (let
    [a : (Array i64 8) (array x x x x x x x x)]
    [w : i64 0]
    (while (< w 5)
      (set!
        (array-ref a w)
        (if (< x y)
          w
          x))
      (set! w (+ w 1)))
    (io.print
      "{} {} {} {} {} {}\n"
      (array-ref a 0)
      (array-ref a 1)
      (array-ref a 2)
      (array-ref a 3)
      (array-ref a 4)
      (array-ref a 5))))

(define (main) : i64
  (g (io.arg-count) 5)
  0)