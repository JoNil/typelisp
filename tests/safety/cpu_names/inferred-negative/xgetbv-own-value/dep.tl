(module dep)

(define (xgetbv [n : i64]) : bool
  false)

(define g
  xgetbv)

(define (f) : i64
  (g 0))