;; Ending a move-aware owner's arena in a later argument of a call that takes
;; the owner must remain rejected (#13472).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(define (closes [_s : String]) : unit
  unit)

(define (eat2 [s : String] [_u : unit]) : unit
  (closes s))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(define (main) : i64
  (let
    [s (arena.make)]
    (begin
      (owning
        [k (in-arena s (string.int->string 77))]
        (eat2 k (arena.destroy-safe! s)))
      0)))