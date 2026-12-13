(import lone_variant)
(import other)

(defmacro (which [value : Expr]) : Expr
  `(match ,value
    [(lone_variant.A 42) 1]
    [(other.A _) 2]))