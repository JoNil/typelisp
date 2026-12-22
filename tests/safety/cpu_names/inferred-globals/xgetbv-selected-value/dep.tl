(module dep)

(import ydep.xgetbv)

(define g
  xgetbv)

(define (f) : i64
  (g "abcd"))