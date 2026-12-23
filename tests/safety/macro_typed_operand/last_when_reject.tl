;; The last body operand of a `when` must be unit too.
(define (main) : i64
  (let
    [x : i64 0]
    (when (< x 1) (set! x 1) 5)
    x))