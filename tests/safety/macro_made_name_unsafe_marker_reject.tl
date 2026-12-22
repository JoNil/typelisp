;; A macro made a parameter named like the checker's hidden unsafe marker, so
;; `ptr-read` needed no `unsafe` and read address 4096 (#12591).
(import stdlib.comptime)

(defmacro (mk [name : Expr]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (f [n : i64] [,nm : unit]) : i64
      (ptr-read (int->ptr (cast n : u64) : (Ptr i64))))))

(mk "\n__typelisp_unsafe_context")

(define (main) : i64
  (f 4096 unit))