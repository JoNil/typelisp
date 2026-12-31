;; As shadowed_scope_owner_let_reject.tl, with a `for` variable shadowed and a box owner (#13444).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.iterator)
(import stdlib.string)

(define (close [v : (Box String)]) : unit
  unit)

(defmacro (cleaning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close
    body
    true))

(define (main) : i64
  (begin
    (for [k (iterator.range 0 1)]
      (let
        [s (arena.make)]
        (cleaning
          [k (in-arena s (box (string.int->string k)))]
          (arena.destroy-safe! s))))
    0))