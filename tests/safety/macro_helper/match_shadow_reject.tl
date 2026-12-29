;; A match pattern binding shadowing a stdlib helper is refused at expansion time.
(defmacro (boom [n : Expr]) : i64
  (match n
    [(comptime.Expr.Int comptime-error) (comptime-error "msg")]
    [_ `1]))

(define (main) : i64
  (boom 5))