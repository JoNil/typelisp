(define (f [y : (& r i64)]) : i64
  (let
    [r : i64 1]
    (let
      [loc : i64 2]
      [t : (Array (& r i64) 1) (array (& loc))]
      (+ (deref y) (deref (array-ref t 0))))))

(define (main) : i64
  0)