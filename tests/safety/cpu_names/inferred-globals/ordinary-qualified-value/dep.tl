(module dep)

(import ydep)

(define g
  ydep.ordinary)

(define (f) : i64
  (g "abcd"))