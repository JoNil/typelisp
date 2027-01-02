(define (f [y : (& r i64)]) : i64
  (let
    [r : i64 1]
    (let
      [loc : i64 2]
      [t : (Tuple (& r i64) i64) (tuple (& loc) 0)]
      (+ (deref y) (deref (tuple-ref t 0))))))

(define (main) : i64
  0)