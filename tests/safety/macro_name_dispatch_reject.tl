;; A dispatch cannot take a prelude macro's name.
(define (and-scalar [a : i64]) : i64
  a)

(defdispatch and (scalar and-scalar))

(define (main) : i64
  1)