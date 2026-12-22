(module dep)

(import ydep.xgetbv)

(define g
  (xgetbv 0))

(define (f) : i64
  g)