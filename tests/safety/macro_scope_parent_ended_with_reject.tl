;; As macro_scope_parent_ended_reject.tl, where an inner `with` holds a copy of the owner: the scope
;; still cleans it (#13415).
(import stdlib.arena)
(import stdlib.comptime)

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(define (look [_k : arena.ArenaPhase]) : unit
  unit)

(define (main) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (begin
          (with ([_w k look]) unit)
          (arena.destroy-safe! s)))
      0)))