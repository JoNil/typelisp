;; A macro cannot imitate a macro hygiene name (#12591).
(import stdlib.comptime)

(defmacro (mk [name : Expr]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (,nm [x : i64]) : i64
      x)))

(mk "__tl_macro_global$stdlib.string|eq")

(define (main) : i64
  42)