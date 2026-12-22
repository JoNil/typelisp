(module dep)

(import ydep.zero as ordinary)

(define g
  (ordinary "abcd"))

(define (f) : i64
  g)