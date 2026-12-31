;; As shadowed_scope_owner_let_reject.tl, with a parameter shadowed and a struct owner (#13444).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(defstruct Named
  (text String)
  (n i64))

(define (close [v : Named]) : unit
  unit)

(defmacro (cleaning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close
    body
    true))

(define (run [k : i64]) : i64
  (let
    [s (arena.make)]
    (begin
      (cleaning
        [k (in-arena s (Named (string.int->string 1111111) k))]
        (arena.destroy-safe! s))
      k)))

(define (main) : i64
  (run 1))