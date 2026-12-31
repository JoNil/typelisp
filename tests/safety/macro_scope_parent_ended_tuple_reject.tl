;; As macro_scope_parent_ended_reject.tl, where a tuple holds a copy of the owner: the scope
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

(define (main) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (let
          [_t (tuple k 1)]
          (arena.destroy-safe! s)))
      0)))