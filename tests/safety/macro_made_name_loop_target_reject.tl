;; A macro-made parameter named like the hidden loop-target marker let `check`
;; accept `break` outside a loop (#12591).
(import stdlib.comptime)

(defmacro (mk [name : Expr]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (f [,nm : i64]) : i64
      (begin
        (break)
        42))))

(mk "\n__typelisp_loop_target")

(define (main) : i64
  (f 0))