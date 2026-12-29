;; A generated macro's hygienic match binder shadows dotted comptime.error.
(import stdlib.comptime)

(defmacro (mk) : Decls
  `(defmacro (boom [n : Expr]) : i64
    (match n
      [(comptime.Expr.Int comptime) (comptime.error "msg")]
      [_ `1])))

(mk)

(define (main) : i64
  (boom 5))