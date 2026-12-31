;; The inner of two scopes whose owners share a name holds the arena's value (#13444).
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
  (let
    [s (arena.make)]
    (begin
      (cleaning
        [k (string.int->string 5)]
        (cleaning
          [k (in-arena s (string.int->string 1111111))]
          (arena.destroy-safe! s)))
      0)))