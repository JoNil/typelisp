(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(defmacro (take) : Expr
  `Op.B)