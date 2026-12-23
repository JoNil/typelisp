(module dep)

(import ydep)

(define g
  (ydep.xgetbv "abcd"))

(define (f) : i64
  g)