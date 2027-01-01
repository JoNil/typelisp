;; Passing a Copy owner to a call that does not end it leaves the cleanup with
;; the scope, which may not run after the owner's arena ended (#13411).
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
          (look k)
          (arena.destroy-safe! s)))
      0)))