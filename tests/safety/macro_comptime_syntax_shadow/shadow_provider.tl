(import comptime)

(defmacro (take-user [x : comptime.Expr]) : i64
  `(let
    [e : comptime.Expr ,x]
    e.v))