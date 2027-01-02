(import stdlib.comptime)

(defmacro (add-one [x : comptime.Expr]) : i64
  `(+ ,x 1))