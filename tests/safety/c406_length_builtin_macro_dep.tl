(module c406_length_builtin_macro_dep)

(defmacro (count-of [x : Expr]) : Expr
  `(length ,x))