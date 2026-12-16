;; A macro may replace a prelude macro: here `and` ignores its operands.
(defmacro (and [a : bool] [b : bool]) : bool
  `(if ,a
    true
    true))

(define (main) : i64
  (if (and false false)
    42
    1))