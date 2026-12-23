;; A whole new value stored into a macro-built owner that moved whole is cleaned
;; up by the scope, though the owner's type has no cleanup of its own (#12698).
(import stdlib.comptime)

(define live : i64
  0)

(defstruct S
  (b (Box i64)))

(define (mks) : S
  (begin
    (set! live (+ live 1))
    (S (box 1))))

(define (closes [_s : S]) : unit
  (set! live (- live 1)))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(define (main) : i64
  (begin
    (owning
      [k (mks)]
      (begin
        (closes k)
        (set! k (mks))))
    live))