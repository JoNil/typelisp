(module dep)

(import ydep.zero as ordinary)

(define g
  ordinary)

(define (f) : i64
  (g "abcd"))