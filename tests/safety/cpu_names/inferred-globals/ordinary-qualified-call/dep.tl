(module dep)

(import ydep)

(define g
  (ydep.ordinary "abcd"))

(define (f) : i64
  g)