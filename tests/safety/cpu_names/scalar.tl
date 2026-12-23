(defmacro (read-index) : Expr
  `(xgetbv (cast 0 : u32)))