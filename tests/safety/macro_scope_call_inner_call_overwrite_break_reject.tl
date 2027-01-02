;; Overwriting a cleanup-hooked move-aware owner inside an inner call argument
;; before a later argument exits early would leak the outer moved argument and
;; must be rejected (#13472).
(import stdlib.comptime)

(define (close-hooked-id [_id : i64]) : unit
  unit)

(defstruct Hooked
  (:cleanup close-hooked)
  (id i64 (:cleanup close-hooked-id)))

(define (id-u [_u : unit]) : i64
  0)

(define (eat3-hooked [h : Hooked] [_n : i64] [_m : i64]) : unit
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
        (eat3-hooked k (id-u (set! k (Hooked 2))) (break))))
    0))