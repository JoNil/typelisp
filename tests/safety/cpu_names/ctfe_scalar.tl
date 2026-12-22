(import stdlib.comptime)

(defmacro (host) : Expr
  (comptime.expr-int (xgetbv 0)))

(define (main) : i64
  0)