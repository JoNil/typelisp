;; A macro cannot make the name from text either.
(import stdlib.comptime)

(defmacro (head) : Expr
  (comptime.expr-var "__tl_array-take!"))

(define (main) : i64
  (head))
