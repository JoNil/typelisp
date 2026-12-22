;; A `when` condition is checked inside an operand that the outer macro drops.
(defmacro (drop-second [a : Expr] [b : Expr]) : Expr
  a)

(define (main) : i64
  (drop-second 0 (when 5 unit)))