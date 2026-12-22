(module dep)

(import ydep.ordinary)

(define g
  ordinary)

(define (f) : i64
  (g "abcd"))