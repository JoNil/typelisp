(define (f [x : i16] [d : i16]) : i64
  (let
    [w : i64 2]
    [cur : i16 d]
    (while (> w 0)
      (set! x (/ x cur))
      (set!
        cur
        (if (= cur (cast -1 : i16))
          (cast 1 : i16)
          (cast -1 : i16)))
      (set! w (- w 1)))
    (cast x : i64)))

(define (main) : i64
  (f (cast -32768 : i16) (cast -1 : i16)))