(import comptime)

(defmacro (m [x : comptime.ExprList]) : i64
  `0)

(define (main) : i64
  (m 42))