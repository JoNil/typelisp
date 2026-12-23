;; The error is at the macro call, also for an expression macro that builds its
;; result only from constructors (#12591).
(import stdlib.comptime)

(defmacro (hold [name : Expr] [body : Expr]) : Expr
  (comptime.expr-let-scope (comptime.expr-string-value name) body body))

(define (main) : i64
  (hold "a b" 42))