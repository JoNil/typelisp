;; A scope that cleans up only an owner it still holds must find it whole: one
;; its arena ended with is not (#13415).
(import stdlib.arena)
(import stdlib.comptime)

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(define (main) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding [k (arena.phase s)] (arena.destroy-safe! s))
      7)))