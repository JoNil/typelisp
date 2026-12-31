;; As macro_scope_parent_ended_reject.tl, where one branch ends the outer phase,
;; and a `try` leaves the scope after it (#13415).
(import stdlib.arena)
(import stdlib.comptime)

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(defenum Checked
  (Ok i64)
  (Err i64))

(define (check [n : i64]) : Checked
  (if (> n 5)
    (Checked.Err n)
    (Checked.Ok n)))

(define (run [n : i64]) : Checked
  (let
    [s (arena.make)]
    [outer (arena.phase s)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (begin
          (if (> n 3)
            (arena.rewind-safe! outer)
            unit)
          (let
            [_ : i64 (try (check n))]
            unit)))
      (Checked.Ok 0))))

(define (main) : i64
  (match (run 9)
    [(Ok n) n]
    [(Err n) n]))