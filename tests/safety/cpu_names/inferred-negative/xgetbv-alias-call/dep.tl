(module dep)

(import ydep.zero as xgetbv)

(define g
  (xgetbv 0))

(define (f) : i64
  g)