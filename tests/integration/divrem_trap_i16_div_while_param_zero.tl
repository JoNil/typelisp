(define (f [x : i16] [d : i16]) : i64
  (let
    [w : i64 2]
    [acc : i16 x]
    (while (> w 0)
      (set! acc (/ x d))
      (set! w (- w 1)))
    (cast acc : i64)))

(define (main) : i64
  (f (cast -32768 : i16) (cast 0 : i16)))