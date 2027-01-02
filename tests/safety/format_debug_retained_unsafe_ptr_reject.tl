(import stdlib.format)

(define (main) : i64
  (let
    [p : (Ptr i64)
      (unsafe
        (int->ptr 16 : (Ptr i64)))]
    [args (format.args "{:?}" p)]
    (string-length (format.format args))))