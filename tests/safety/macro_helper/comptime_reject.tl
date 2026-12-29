(import user.comptime)

(defmacro (size) : i64
  (expr-int (comptime.expr-list-length 1)))

(define (main) : i64
  (size))