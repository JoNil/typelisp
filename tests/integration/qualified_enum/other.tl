(import stdlib.option)
(import (option.option u64) as o)

(defenum E
  (B)
  (A u64))

;; 42 only for an unsigned payload, where the subtraction wraps.
(define (unsigned [n : u64]) : i64
  (if (< (- n 43) 1)
    1
    42))

(define (take [e : other.E]) : i64
  (match e
    [(other.E.A n) (unsigned n)]
    [other.E.B 2]))

(define (own) : bool
  (and
    (= (take (other.E.A 42)) 42)
    (= (take other.E.B) 2)
    (=
      (match (o.Option.Some 42)
        [(o.Option.Some n) (unsigned n)]
        [o.Option.None 2])
      42)))

(defmacro (expand [value : Expr]) : Expr
  `(match (other.E.A ,value)
    [(other.E.A n) (other.take (other.E.A n))]
    [other.E.B 2]))