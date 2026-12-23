;; The operand names a binder that only the expansion makes.
(import stdlib.comptime)

(defmacro (with-seven [name : Expr] [v : i64]) : i64
  (match name
    [(comptime.Expr.Var spelled)
      (comptime.expr-let-scope spelled `(cast 7 : i64) v)]
    [_ (comptime.comptime-error "expected a name")]))

(define (main) : i64
  (with-seven x (+ x 1)))