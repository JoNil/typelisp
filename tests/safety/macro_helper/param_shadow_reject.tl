;; A macro parameter shadowing a stdlib helper is refused at expansion time.
(defmacro (boom [comptime-error : Expr]) : i64
  (comptime-error "msg"))

(define (main) : i64
  (boom 1))