;; Overwriting a cleanup-hooked move-aware owner in a later argument before an
;; early exit would leak the earlier moved argument and must be rejected (#13472).
(import stdlib.comptime)

(define (close-hooked-id [_id : i64]) : unit
  unit)

(defstruct Hooked
  (:cleanup close-hooked)
  (id i64 (:cleanup close-hooked-id)))

(define (eat2-hooked [h : Hooked] [_n : i64]) : unit
  (close-hooked h))

(defmacro (owning-hooked [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-hooked
    body
    true))

(define (main) : i64
  (begin
    (while true
      (owning-hooked
        [k (Hooked 1)]
        (eat2-hooked
          k
          (begin
            (set! k (Hooked 2))
            (break)))))
    0))