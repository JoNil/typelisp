;; A typed rest operand is checked even when the expansion drops the rest.
(defmacro (skip-all [n : Expr] [body : unit ...]) : Expr
  n)

(define (main) : i64
  (skip-all 0 5))