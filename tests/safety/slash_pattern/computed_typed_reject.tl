(import gen)
(import stdlib.comptime)

(defmacro (is-b [v : Expr]) : i64
  (comptime.expr-match
    v
    (comptime.match-arm-list-cons
      (comptime.match-arm
        (comptime.pattern-variant
          "gen.K.P"
          (comptime.pattern-list-cons
            (comptime.pattern-binding-typed
              (comptime.string-append "gen/" "B")
              `gen.E)
            (comptime.pattern-list-empty)))
        (comptime.expr-int 1))
      (comptime.match-arm-list-cons
        (comptime.match-arm (comptime.pattern-wildcard) (comptime.expr-int 2))
        (comptime.match-arm-list-empty)))))

(define (main) : i64
  (is-b (gen.K.P gen.E.B)))