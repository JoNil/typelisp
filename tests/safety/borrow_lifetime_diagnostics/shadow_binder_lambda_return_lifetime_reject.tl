(define (f [y : (& r i64)]) : i64
  (let
    [r : i64 1]
    (let
      [loc : i64 2]
      [g
        (lambda () : (& r i64)
          (& loc))]
      (+ (deref y) (deref (g))))))

(define (main) : i64
  0)