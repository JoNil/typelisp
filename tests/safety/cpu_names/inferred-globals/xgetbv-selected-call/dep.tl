(module dep)

(import ydep.xgetbv)

(define g
  (xgetbv "abcd"))

(define (f) : i64
  g)