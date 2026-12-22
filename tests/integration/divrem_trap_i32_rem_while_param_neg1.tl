(define (f [x : i32] [d : i32]) : i64
  (let
    [w : i64 2]
    (while (> w 0)
      (set! x (% x d))
      (set! w (- w 1))))
  (cast x : i64))

(define (main) : i64
  (f (cast -2147483648 : i32) (cast -1 : i32)))