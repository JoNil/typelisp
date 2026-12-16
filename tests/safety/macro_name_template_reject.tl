;; No template survives specialization, but its name is checked all the same.
(define (and [comptime N : bool] [a : bool] [b : bool]) : bool
  true)

(define (main) : i64
  (if (and false false false)
    42
    1))