(define (f [c : bool] [y : (& r i64)]) : i64
  (let
    [r : i64 1]
    (let
      [loc : i64 2]
      [z : (& r i64)
        (if c
          (& loc)
          (& r))]
      (+ (deref y) (deref z)))))

(define (main) : i64
  0)