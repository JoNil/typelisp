(import dep)

(define g
  (+ dep.g 1))

(define (f) : i64
  g)
