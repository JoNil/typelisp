(import stdlib.comptime)
(import my_pure as io)

(defmacro (use-io) : Expr
  (comptime.expr-int (io.pure-val)))

(define (main) : i64
  (io.make-val))