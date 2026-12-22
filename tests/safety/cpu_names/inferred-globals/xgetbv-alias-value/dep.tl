(module dep)

(import ydep.zero as xgetbv)

(define g
  xgetbv)

(define (f) : i64
  (g "abcd"))