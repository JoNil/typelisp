;; As macro_scope_parent_ended_reject.tl, where the owner reached a call only as the value of its argument form: the scope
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
          (look
            (begin
              k))
          (arena.destroy-safe! s)))
      0)))