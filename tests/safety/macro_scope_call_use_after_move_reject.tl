;; Deferring move-aware owner disarming to call completion must still reject
;; reading the moved owner in a later argument (#13472).
(import stdlib.comptime)
(import stdlib.string)

(define (closes [_s : String]) : unit
  unit)

(define (eat2 [a : String] [_n : i64]) : unit
  (closes a))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(define (main) : i64
  (begin
    (owning [k "a"] (eat2 k (string.string-length (& k))))
    0))