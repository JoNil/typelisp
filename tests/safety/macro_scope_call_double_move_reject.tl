;; Deferring move-aware owner disarming to call completion must still reject
;; double-moving the owner in the same call (#13472).
(import stdlib.comptime)

(define (closes [_s : String]) : unit
  unit)

(define (eat-two [a : String] [b : String]) : unit
  (begin
    (closes a)
    (closes b)))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(define (main) : i64
  (begin
    (owning [k "a"] (eat-two k k))
    0))