;; `(and false false)` would be the prelude macro, not this function.
(define (and [a : bool] [b : bool]) : bool
  (if a
    true
    true))

(define (main) : i64
  (if (and false false)
    42
    1))