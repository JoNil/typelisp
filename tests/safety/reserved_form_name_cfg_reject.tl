;; `(cfg verbose 20 30)` would be the conditional-compilation form.
(define (cfg [flag : bool] [a : i64] [b : i64]) : i64
  (if flag
    a
    b))

(define (main) : i64
  (let
    [verbose true]
    (cfg verbose 20 30)))