;; A lambda parameter shadowing a helper module alias is refused, not treated as a helper.
(import stdlib.comptime as ct)

(defmacro (boom) : i64
  (let
    [f : (-> i64 Expr)
      (lambda ([ct : i64]) : Expr
        (ct.error "msg"))]
    (f 1)))

(define (main) : i64
  42)