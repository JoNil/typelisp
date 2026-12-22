(module dep)

(define (xgetbv [n : i64]) : bool
  false)

(define g
  (xgetbv 0))

(define (f) : i64
  g)