(import stdlib.comptime)

(defstruct Wrapped
  (text String))

(defstruct SlotHolder
  (:lifetimes r)
  (slot (&mut r (-> (& k Wrapped) String i64))))

(defmacro (typed-field [binding : ExprBindingClause] [body : Expr]) : Expr
  (comptime.expr-match
    (comptime.expr-binding-clause-init binding)
    (comptime.match-arm-list-cons
      (comptime.match-arm
        (comptime.pattern-variant
          "SlotHolder"
          (comptime.pattern-list-cons
            (comptime.pattern-binding-typed
              (comptime.expr-binding-clause-name binding)
              (comptime.expr-binding-clause-type binding))
            (comptime.pattern-list-empty)))
        body)
      (comptime.match-arm-list-empty))))

(define (bad-field [s : (SlotHolder r)]) : i64
  (typed-field
    [x : (&mut r (-> (& k Wrapped) (in k String) i64)) s]
    (let
      [_y x]
      0)))

(define (main) : i64
  0)