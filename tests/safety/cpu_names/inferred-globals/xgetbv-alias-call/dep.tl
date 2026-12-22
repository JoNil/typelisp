(module dep)

(import ydep.zero as xgetbv)

(define g
  (xgetbv "abcd"))

(define (f) : i64
  g)