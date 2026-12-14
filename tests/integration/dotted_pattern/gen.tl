(import stdlib.comptime)

(defenum E
  (A i64)
  (B)
  (C))

(defenum K
  (P E)
  (Q i64))

(defmacro (is-b [value : Expr]) : Expr
  `(match ,value
    [(gen.K.P gen.E.B) 1]
    [_ 2]))

;; A name a template binds stays a binder.
(defmacro (payload [value : Expr]) : Expr
  `(match ,value
    [(gen.K.P e)
      (match e
        [(gen.E.A n) n]
        [_ 0])]
    [(gen.K.Q n) n]))

;; A computed name follows the same rule as a written one.
(defmacro (is-named [value : K] [name : Expr]) : i64
  (match name
    [(comptime.Expr.Var spelling)
      (comptime.expr-match
        value
        (comptime.match-arm-list-cons
          (comptime.match-arm
            (comptime.pattern-variant
              "gen.K.P"
              (comptime.pattern-list-cons
                (comptime.pattern-binding spelling)
                (comptime.pattern-list-empty)))
            (comptime.expr-int 1))
          (comptime.match-arm-list-cons
            (comptime.match-arm
              (comptime.pattern-wildcard)
              (comptime.expr-int 2))
            (comptime.match-arm-list-empty))))]
    [_ (comptime.comptime-error "expected a name")]))