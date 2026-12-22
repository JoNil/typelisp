(module dep)

(import ydep)

(define g
  (ydep.xgetbv 0))

(define (f) : i64
  g)