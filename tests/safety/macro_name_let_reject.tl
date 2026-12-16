;; A `let` value of function type cannot take a prelude macro's name.
(define (always [a : bool] [b : bool]) : bool
  true)

(define (main) : i64
  (let
    [and always]
    (if (and false false)
      42
      1)))