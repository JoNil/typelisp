(import stdlib.io)
(import stdlib.string)

(define (f [mode : i64] [x : i8]) : i64
  (let
    [w : i64 2]
    (while (> w 0)
      (cond
        [(= mode 0) (set! x (/ x -1))]
        [(= mode 1) (set! x (% x -1))]
        [(= mode 2) (set! x (/ x 0))]
        [else (set! x (% x 0))])
      (set! w (- w 1))))
  (cast x : i64))

(define (main) : i64
  (f (string.>int (io.arg 1)) (cast -128 : i8)))