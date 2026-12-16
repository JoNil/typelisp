;; #11732: a macro copies one store under with-scratch, into a scratch local,
;; and again through the caller's `&mut`; the copies share expression ids, and
;; the first's region tag does not excuse the second.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.comptime)

(defstruct HS
  (s String)
  (n i64))

(defmacro (two [binding : ExprBindingClause ...] [body : Expr]) : Expr
  (let
    [clause (comptime.expr-binding-clause-list-nth binding 0)]
    `(begin
      (with-scratch
        ,(comptime.expr-let-scope
          (comptime.expr-binding-clause-name clause)
          (comptime.expr-binding-clause-init clause)
          body)
        unit)
      ,body)))

(define (f [m : (&mut HS)]) : unit
  (two [m (HS "" 0)] (set! m.s (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [k (HS "" 0)]
    (with-arena z (f (&mut k)))
    (string.string-length (string.append k.s "x"))))