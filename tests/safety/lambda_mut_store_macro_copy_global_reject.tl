;; #11671: one macro copy passes a harmless lambda, the other the global function it shadows.
(import stdlib.string)
(import stdlib.comptime)

(define kept : String
  "")

(define (keep) : unit
  (set! kept (string.append "ab" "cd")))

;; `body` under the binding and as it stands: both copies share expression ids.
(defmacro (bound-then-free [binding : ExprBindingClause ...] [body : Expr]) : Expr
  (let
    [clause (comptime.expr-binding-clause-list-nth binding 0)]
    [bound
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name clause)
        (comptime.expr-binding-clause-init clause)
        body)]
    `(begin
      ,bound
      ,body)))

(define (run-in [f : (-> unit)]) : unit
  (with-arena z (f)))

(define (main) : i64
  (begin
    (bound-then-free
      [keep
        (lambda () : unit
          unit)]
      (run-in keep))
    42))