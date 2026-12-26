(import stdlib.comptime)

(define (pure-val) : i64
  42)

(defmacro (make-val) : i64
  (comptime.expr-int 42))