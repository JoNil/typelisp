;; As shadowed_scope_owner_let_reject.tl, with a `match` binding shadowed (#13444).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(define (close [v : String]) : unit
  unit)

(defmacro (cleaning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close
    body
    true))

(define (main) : i64
  (match (tuple (cast 1 : i64) 2)
    [(tuple k _)
      (let
        [s (arena.make)]
        (begin
          (cleaning
            [k (in-arena s (string.int->string 1111111))]
            (arena.destroy-safe! s))
          k))]))