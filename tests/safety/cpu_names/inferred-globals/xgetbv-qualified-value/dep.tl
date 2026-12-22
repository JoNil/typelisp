(module dep)

(import ydep)

(define g
  ydep.xgetbv)

(define (f) : i64
  (g "abcd"))