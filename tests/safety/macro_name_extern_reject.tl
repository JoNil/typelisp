;; An extern cannot take a prelude macro's name.
(unsafe
  (extern (when [a : i64]) : i64))

(define (main) : i64
  1)