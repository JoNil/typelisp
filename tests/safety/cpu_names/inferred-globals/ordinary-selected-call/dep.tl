(module dep)

(import ydep.ordinary)

(define g
  (ordinary "abcd"))

(define (f) : i64
  g)