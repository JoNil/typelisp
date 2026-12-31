;; As shadowed_scope_owner_let_reject.tl, with the arena rewound (#13444).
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
    [k : i64 1]
    (begin
      (let
        [p (arena.phase s)]
        (cleaning
          [k (in-arena s (string.int->string 1111111))]
          (arena.rewind-safe! p)))
      (arena.destroy-safe! s)
      k)))