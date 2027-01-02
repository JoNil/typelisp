(import comptime)

(defmacro (m [x : comptime.Expr]) : i64
  `0)

(define (main) : i64
  (m 42))