;; As macro_scope_parent_ended_reject.tl, where a C function pointer borrowed the owner: the scope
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

(define (run [peek : (CFunc non-null (-> arena.ArenaPhase unit))]) : unit
  (let
    [s (arena.make)]
    (rewinding
      [k (arena.phase s)]
      (begin
        (peek k)
        (arena.destroy-safe! s)))))

(define (main) : i64
  0)