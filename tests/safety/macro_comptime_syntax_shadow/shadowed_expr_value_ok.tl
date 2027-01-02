(import comptime)

(defmacro (m [x : comptime.Expr]) : i64
  `(let
    [e : comptime.Expr ,x]
    e.v))

(define (main) : i64
  (m (comptime.Expr 42)))