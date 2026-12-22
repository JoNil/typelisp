;; A last rest operand is checked as unit when the expansion adds a value after it.
(defmacro (then-zero [body : unit ...]) : Expr
  `(begin
    ,@body
    0))

(define (main) : i64
  (then-zero 5))