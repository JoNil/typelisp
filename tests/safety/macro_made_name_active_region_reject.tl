;; A macro-made parameter named like the hidden active-region marker crashed the
;; checker (#12591).
(import stdlib.comptime)

(defstruct a
  (x i64))

(defmacro (mk [name : Expr]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (f [k : i64] [,nm : a]) : (Box i64)
      (box k))))

(mk "\n__typelisp_active_region")

(define (main) : i64
  (deref (f 42 (a 0))))