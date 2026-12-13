;; #11671: one macro copy calls a harmless lambda, the other a function that stores.
(import stdlib.string)
(import stdlib.comptime)

(define kept : String
  "")

(define (keep) : unit
  (set! kept (string.append "ab" "cd")))

;; `body` once under each binding: both copies share expression ids.
(defmacro (under-each [bindings : ExprBindingClause ...] [body : Expr]) : Expr
  (let
    [first (comptime.expr-binding-clause-list-nth bindings 0)]
    [second (comptime.expr-binding-clause-list-nth bindings 1)]
    [left
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name first)
        (comptime.expr-binding-clause-init first)
        body)]
    [right
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name second)
        (comptime.expr-binding-clause-init second)
        body)]
    `(begin
      ,left
      ,right)))

(define (main) : i64
  (begin
    (under-each
      [f
        (lambda () : unit
          unit)]
      [f keep]
      (with-arena z (f)))
    42))