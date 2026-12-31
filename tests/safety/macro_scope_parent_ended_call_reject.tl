;; As macro_scope_parent_ended_reject.tl, where a call ends the arena in a loop
;; (#13415).
(import stdlib.arena)
(import stdlib.comptime)

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(define (release [owner : (arena.Arena r) (:invalidate r)]) : unit
  (arena.destroy-safe! owner))

(define (main) : i64
  (let
    [s (arena.make)]
    [n : i64 0]
    (begin
      (rewinding
        [k (arena.phase s)]
        (while (< n 5)
          (begin
            (set! n (+ n 1))
            (release s)
            (break))))
      n)))