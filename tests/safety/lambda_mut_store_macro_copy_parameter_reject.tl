;; #11705: one macro copy calls the parameter, which callers answer for, the other a lambda that stores.
(import stdlib.string)
(import stdlib.comptime)

(define kept : String
  "")

(define (keep) : unit
  (set! kept (string.append "ab" "cd")))

;; `body` under the binding and as it stands: both copies share expression ids.
(defmacro (free-then-bound [binding : ExprBindingClause ...] [body : Expr]) : Expr
  (let
    [clause (comptime.expr-binding-clause-list-nth binding 0)]
    [bound
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name clause)
        (comptime.expr-binding-clause-init clause)
        body)]
    `(begin
      ,body
      ,bound)))

(define (go [f : (-> unit)]) : unit
  (free-then-bound
    [f
      (lambda () : unit
        (keep))]
    (with-arena z (f))))

(define (idle) : unit
  unit)

(define (main) : i64
  (begin
    (go idle)
    42))