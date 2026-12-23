;; Where only one path moved the owner whole, storing a part into it is wrong at
;; the store, not at the move.
(import stdlib.comptime)

(defstruct G
  (fd i64)
  (n (Box i64)))

(define (close-g [_g : G]) : unit
  unit)

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-g
    body
    true))

(define (main) : i64
  (begin
    (owning
      [k (G 1 (box 1))]
      (begin
        (if (= k.fd 1)
          (close-g k)
          unit)
        (set! k.n (box 2))))
    0))