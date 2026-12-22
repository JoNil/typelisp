(module dep)

(define (xgetbv [r : (& i64)]) : i64
  (deref r))

(define (f) : i64
  (let
    [h xgetbv]
    (h 5)))