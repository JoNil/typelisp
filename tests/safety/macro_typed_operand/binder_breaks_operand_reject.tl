;; The operand is an i64 for the caller, but the new `x` it moves under is a String.
(import stdlib.comptime)

(defmacro (under [name : Expr] [v : i64]) : i64
  (match name
    [(comptime.Expr.Var spelled)
      (comptime.expr-let-scope
        spelled
        `"seven"
        `(let
          [t : i64 ,v]
          t))]
    [_ (comptime.comptime-error "expected a name")]))

(define (main) : i64
  (let
    [x : i64 0]
    (under x (+ x 1))))