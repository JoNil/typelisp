(import stdlib.comptime)

(defstruct Wrapped
  (text String))

(defmacro (typed-match [binding : ExprBindingClause] [body : Expr]) : Expr
  (comptime.expr-match
    (comptime.expr-binding-clause-init binding)
    (comptime.match-arm-list-cons
      (comptime.match-arm
        (comptime.pattern-binding-typed
          (comptime.expr-binding-clause-name binding)
          (comptime.expr-binding-clause-type binding))
        body)
      (comptime.match-arm-list-empty))))

(define (bad-match [slot : (&mut r (-> (& k Wrapped) String i64))]) : i64
  (typed-match
    [x : (&mut r (-> (& k Wrapped) (in k String) i64)) slot]
    (let
      [_y x]
      0)))

(define (main) : i64
  0)