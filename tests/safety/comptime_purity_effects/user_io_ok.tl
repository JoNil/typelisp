(import stdlib.comptime)
(import io)

(defmacro (use-io) : Expr
  (comptime.expr-int (io.pure-val)))

(define (main) : i64
  (io.make-val))