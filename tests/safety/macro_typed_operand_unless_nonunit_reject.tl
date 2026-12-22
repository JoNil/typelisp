;; A non-final `unless` body operand must be unit.
(define (main) : i64
  (let
    [x : i64 0]
    (unless (> x 1) "lost" (set! x 1))
    x))