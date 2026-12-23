;; Control for macro_made_name_unsafe_marker_reject.tl: with an ordinary name the
;; read is rejected where it is written (#12591).
(import stdlib.comptime)

(defmacro (mk [name : Expr]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (f [n : i64] [,nm : unit]) : i64
      (ptr-read (int->ptr (cast n : u64) : (Ptr i64))))))

(mk "plain")

(define (main) : i64
  (f 4096 unit))