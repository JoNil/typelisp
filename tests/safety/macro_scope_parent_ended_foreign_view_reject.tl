;; As macro_scope_parent_ended_foreign_reject.tl, where the foreign function returns a
;; reference (#13444).
(import stdlib.arena)
(import stdlib.comptime)

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(unsafe
  (extern (peek [r : (& i64)] [k : arena.ArenaPhase]) : (& i64) (:symbol "peek") (:safe)))

(define (main) : i64
  (let
    [s (arena.make)]
    [n : i64 1]
    (begin
      (rewinding
        [k (arena.phase s)]
        (begin
          (let
            [seen (peek (& n) k)]
            unit)
          (arena.destroy-safe! s)))
      0)))