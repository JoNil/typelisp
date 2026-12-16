;; A global value of function type cannot take a prelude macro's name.
(define (always [a : bool] [b : bool]) : bool
  true)

(define and
  always)

(define (main) : i64
  (if (and false false)
    42
    1))