;; As shadowed_scope_owner_let_reject.tl, with a `with` owner that refers into the arena (#13444).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(defstruct View
  (:lifetimes r)
  (text (& r str)))

(define (close [v : (View r)]) : unit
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
    [k : i64 1]
    (let
      [t (in-arena s (string.int->string 1111111))]
      (begin
        (with
          ([k (in-arena s (View (& t))) close])
          (begin
            (close k)
            (arena.destroy-safe! s)))
        k))))