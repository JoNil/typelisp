(import stdlib.comptime)

;; Expands inside the transformer that calls it, so it makes that one's name.
(defmacro (reference) : comptime.Expr
  `(comptime.expr-var (comptime.syntax-name-fresh "n")))