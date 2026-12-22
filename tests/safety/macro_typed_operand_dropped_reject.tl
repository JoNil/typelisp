;; A typed macro operand is checked even when the expansion drops it.
(defmacro (first-of [a : Expr] [b : i64]) : Expr
  a)

(define (main) : i64
  (first-of 0 true))