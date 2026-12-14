;; A library whose `and` no bare call could reach.
(define (answer) : i64
  42)

(define (and [a : bool] [b : bool]) : bool
  true)