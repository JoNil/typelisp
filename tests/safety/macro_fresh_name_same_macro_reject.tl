;; Two expansions of one macro make two names.
(import stdlib.comptime)

(defmacro (bind-or-read [bind : Expr] [body : Expr]) : Expr
  (let
    [n (comptime.syntax-name-fresh "n")]
    (if (comptime.expr-bool-value bind)
      (comptime.expr-let-scope n `(cast 5 : i64) body)
      (comptime.expr-var n))))

(define (main) : i64
  (bind-or-read true (bind-or-read false 0)))