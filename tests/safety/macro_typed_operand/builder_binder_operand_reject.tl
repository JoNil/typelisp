;; The operand names a binder that only the expansion would make. The caller's error
;; comes before the macro's own one, a call that compile-time code cannot make.
(defmacro (with-seven [name : Expr] [v : i64]) : Expr
  (comptime.expr-let (comptime.let-binding name (comptime.expr-int 7)) v))

(define (main) : i64
  (with-seven x (+ x 1)))