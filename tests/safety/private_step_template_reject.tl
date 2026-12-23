;; A user macro's template is user source.
(import stdlib.comptime)

(defmacro (take-first [items : Expr] [live : Expr]) : Expr
  `(__tl_array-take! ,items ,live 0))

(define (main) : i64
  0)
