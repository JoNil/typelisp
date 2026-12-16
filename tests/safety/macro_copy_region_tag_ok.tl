;; #11732: when every macro copy of a store is under with-scratch, into a
;; scratch local, the store keeps its region tag and the call is accepted.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.comptime)

(defstruct HS
  (s String)
  (n i64))

(defmacro (both [binding : ExprBindingClause ...] [body : Expr]) : Expr
  (let
    [clause (comptime.expr-binding-clause-list-nth binding 0)]
    [name (comptime.expr-binding-clause-name clause)]
    [init (comptime.expr-binding-clause-init clause)]
    `(begin
      (with-scratch ,(comptime.expr-let-scope name init body) unit)
      (with-scratch ,(comptime.expr-let-scope name init body) unit))))

(define (f [m : (&mut HS)]) : unit
  (both [m (HS "" 0)] (set! m.s (string.append "ab" "cd")))
  (set! m.n (+ m.n 1)))

(define (main) : i64
  (let
    [k (HS "" 0)]
    (with-arena z (f (&mut k)))
    (- k.n 1)))