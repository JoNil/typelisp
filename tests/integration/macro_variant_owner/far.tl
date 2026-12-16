;; A module between the macros' enum and the entry: `ops` reaches this `Op` and
;; `Far` only by name.
(defenum Op
  (D i64)
  (E i64))

(defenum Far
  (X i64)
  (Y i64))

(defmacro (mk-op) : Expr
  `(Op.D 5))

(defmacro (mk-far) : Expr
  `(Far.X 6))

(define (op-score [o : Op]) : i64
  (match o
    [(D x) x]
    [(E x) (+ x 200)]))

(define (far-score [o : Far]) : i64
  (match o
    [(X x) x]
    [(Y x) (+ x 300)]))