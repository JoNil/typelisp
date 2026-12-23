;; The bare name is refused too: a macro could make it the head of a form.
(import stdlib.comptime)

(defmacro (apply1 [head : Expr] [operand : Expr]) : Expr
  `(,head ,operand))

(define (main) : i64
  (apply1 __tl_for-owned-state 0))
