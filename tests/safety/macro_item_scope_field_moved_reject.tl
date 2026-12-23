;; The rule is that of the scope, not of the `for` macro: a user macro may build
;; the same scope.
(import stdlib.comptime)

(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct Pair
  (:cleanup close-pair)
  (a Handle (:owned))
  (b Handle (:owned)))

(defmacro (owning [clause : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name clause)
    (comptime.expr-binding-clause-init clause)
    `close-pair
    body
    true))

(define (main) : i64
  (begin
    (owning [item (Pair (Handle 1) (Handle 10))] (close-handle item.a))
    closed))