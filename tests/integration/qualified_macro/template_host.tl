(import left as right)
(import right as r)

(defmacro (via-left) : Expr
  `(right.answer))

(defmacro (via-right) : Expr
  `(r.answer))

(defmacro (via-nested) : Expr
  `(+ (via-right) (- (r.sibling-macro) 42)))