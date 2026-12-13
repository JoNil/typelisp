;; `other` declares the same names with other payload types. Each check returns
;; 42 only when the qualifier reaches this module's signed payload.
(import stdlib.option)
(import (option.option i64) as o)

(defenum E
  (A i64)
  (B))

(define (signed [n : i64]) : i64
  (if (< (- n 43) 0)
    42
    1))

(define (take [e : gen.E]) : i64
  (match e
    [(gen.E.A n) (signed n)]
    [gen.E.B 2]))

(define (inferred) : i64
  (match (gen.E.A 42)
    [(A n)
      (if (< (- n 43) 0)
        42
        1)]
    [B 2]))

(define (nullary) : i64
  (match E.B
    [gen.E.B 42]
    [(gen.E.A _) 1]))

(define (generated) : i64
  (match (o.Option.Some 42)
    [(o.Option.Some n) (signed n)]
    [o.Option.None 2]))

(define (own) : bool
  (and
    (= (take (gen.E.A 42)) 42)
    (= (inferred) 42)
    (= (take gen.E.B) 2)
    (= (nullary) 42)
    (= (generated) 42)))

(defmacro (expand [value : Expr]) : Expr
  `(match (gen.E.A ,value)
    [(gen.E.A n) (gen.take (gen.E.A n))]
    [gen.E.B 2]))