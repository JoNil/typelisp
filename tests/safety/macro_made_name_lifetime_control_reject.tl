;; Control for macro_made_name_lifetime_string_reject.tl: the same macro with the
;; lifetime made as a symbol, and an ordinary name (#12591).
(import stdlib.comptime)

(define G : (Box i64)
  (box 7))

(defmacro (mk [lt : Expr] [body : Expr]) : Decls
  (let
    [ty0 : Expr
      (comptime.expr-call
        (comptime.expr-var "&")
        (comptime.expr-list-cons
          (comptime.expr-var (comptime.expr-string-value lt))
          (comptime.expr-list-cons `i64 (comptime.expr-list-empty))))]
    [ty
      (comptime.expr-list-type-nth
        (comptime.expr-list-cons `(type ,ty0) (comptime.expr-list-empty))
        0)]
    `(define (peek [d : ,ty]) : ,ty
      ,body)))

(mk "plain" (& (deref G)))

(define (main) : i64
  (let
    [k : i64 1]
    [r (peek (& k))]
    (begin
      (set! G (box 99))
      (let
        [c : (Box i64) (box 55)]
        (+ (deref r) (* 0 (deref c)))))))