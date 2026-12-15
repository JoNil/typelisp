;; A binding clause names what it binds, dotted or not: only a name written in
;; a pattern is read as a variant (#11753).
(import stdlib.comptime)
(import stdlib.iterator)

(defstruct Pt
  (x i64)
  (y i64))

(defenum Color
  (Red)
  (Green))

(defenum E
  (A i64)
  (B))

(defenum K
  (P E))

(defstruct It
  (n i64))

(defenum Step
  (Item i64)
  (Done))

(define (into-iterator [i : It]) : It
  i)

(define (into-next [i : (&mut i It)]) : Step
  (if (> i.n 3)
    Done
    (begin
      (+= i.n 1)
      (Step.Item i.n))))

;; The clause names a place to set.
(defmacro (put! [c : ExprBindingClause]) : unit
  `(set!
    ,(comptime.expr-var (comptime.expr-binding-clause-name c))
    ,(comptime.expr-binding-clause-init c)))

;; The clause names a variant to match.
(defmacro (table [cs : ExprBindingClause ...]) : i64
  (let
    [out : comptime.Expr `0]
    [i : i64 0]
    (while (< i (comptime.expr-binding-clause-list-length cs))
      (let
        [c : comptime.ExprBindingClause
          (comptime.expr-binding-clause-list-nth cs i)]
        (set!
          out
          `(+
            ,out
            (match ,(comptime.expr-var (comptime.expr-binding-clause-name c))
              [Color.Red ,(comptime.expr-binding-clause-init c)]
              [Color.Green 20])))
        (+= i 1)))
    out))

;; `pattern-binding` builds a binder, whatever its name: the one arm matches
;; every value.
(defmacro (bind-payload [value : Expr] [name : Expr] [body : Expr]) : i64
  (match name
    [(comptime.Expr.Var spelling)
      (comptime.expr-match
        value
        (comptime.match-arm-list-cons
          (comptime.match-arm
            (comptime.pattern-variant
              "K.P"
              (comptime.pattern-list-cons
                (comptime.pattern-binding spelling)
                (comptime.pattern-list-empty)))
            body)
          (comptime.match-arm-list-empty)))]
    [_ (comptime.comptime-error "expected a name")]))

(define (main) : i64
  (let
    [p : Pt (Pt 1 2)]
    [counted : i64 0]
    [walked : i64 0]
    (put! [p.x 40])
    (for [a.b (iterator.range 0 4)]
      (+= counted a.b))
    (for [a.b (It 0)]
      (+= walked a.b))
    (if (and
      (= (+ p.x p.y) 42)
      (= (table [Color.Red 7] [Color.Green 3]) 27)
      (= counted 6)
      (= walked 10)
      (any? [a.b (iterator.range 0 4)]
        (= a.b 3))
      (all? [a.b (iterator.range 0 4)]
        (< a.b 4))
      (= (bind-payload (K.P (E.A 5)) E.B 5) 5))
      42
      1)))