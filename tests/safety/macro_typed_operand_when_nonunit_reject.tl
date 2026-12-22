;; A non-final `when` body operand must be unit.
(define (main) : i64
  (let
    [x : i64 0]
    (when (< x 1) 5 (set! x 1))
    x))