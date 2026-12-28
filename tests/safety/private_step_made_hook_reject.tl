;; A fresh private name that another builder takes is reported by its text.
(import stdlib.comptime)

(defmacro (hook) : Expr
  (comptime.module-hook "" (comptime.syntax-name-fresh "__tl_array-take!")))

(define (main) : i64
  (hook))