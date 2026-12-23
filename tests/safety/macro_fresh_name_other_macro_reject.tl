;; A fresh name another macro binds is not this one's, whatever its text.
(import stdlib.comptime)

(defmacro (bind-n [body : Expr]) : Expr
  (comptime.expr-let-scope
    (comptime.syntax-name-fresh "n")
    `(cast 5 : i64)
    body))

(defmacro (read-n) : Expr
  (comptime.expr-var (comptime.syntax-name-fresh "n")))

(define (main) : i64
  (bind-n (read-n)))