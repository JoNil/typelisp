;; Conditionally overwriting a move-aware arena owner in a later argument keeps
;; the owner live on the taken branch, so destroying its arena before scope exit
;; must still be rejected (#13472).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(define (closes [_s : String]) : unit
  unit)

(define (eat2 [s : String] [_n : i64]) : unit
  (closes s))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(define (bad [flag : bool]) : unit
  (let
    [s (arena.make)]
    (owning
      [k (in-arena s (string.int->string 1))]
      (begin
        (eat2
          k
          (if flag
            (begin
              (set! k (in-arena s (string.int->string 2)))
              0)
            0))
        (arena.destroy-safe! s)))))

(define (main) : i64
  (begin
    (bad true)
    0))