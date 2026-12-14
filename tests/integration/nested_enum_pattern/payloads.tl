;; The entry modules declare the same names with other payloads and fields, so
;; resolving one of these against the entry module is a type error.
(import stdlib.option)

(defenum Op
  (A)
  (B)
  (C))

(import (option.option Op) as ops)

(defenum Val
  (I i64)
  (S i64 i64)
  (N))

(defstruct Pt
  (x i64)
  (y i64))

(defenum Nest
  (V Val)
  (P Pt)
  (L Op))

(defenum ResultNum
  (Ok i64)
  (Err i64))

(define (pattern [val : Val]) : i64
  (match (Nest.V val)
    [(Nest.V (I n)) n]
    [(Nest.V (S a b)) (+ a b)]
    [(Nest.V (N)) 7]
    [_ 8]))

(define (constructor) : i64
  (match (Nest.V (S 40 2))
    [(Nest.V (Val.S a b)) (+ a b)]
    [_ 8]))

(define (nullary) : i64
  (match (Nest.L C)
    [(Nest.L (Op.C)) 42]
    [_ 8]))

(define (struct-payload) : i64
  (match (Nest.P (Pt 42 1))
    [(Nest.P (Pt x _)) x]
    [_ 8]))

(define (generated) : i64
  (match (ops.Option.Some (Op.C))
    [(Some (A)) 1]
    [(Some (B)) 2]
    [(Some (C)) 42]
    [(None) 8]))

(define (checked [n : i64]) : ResultNum
  (if (< n 50)
    (Ok n)
    (Err n)))

(define (tried [n : i64]) : ResultNum
  (Ok (+ (try (checked n)) 1)))

(define (own) : bool
  (and
    (= (pattern (Val.I 42)) 42)
    (= (pattern (Val.S 40 2)) 42)
    (= (pattern (Val.N)) 7)
    (= (constructor) 42)
    (= (nullary) 42)
    (= (struct-payload) 42)
    (= (generated) 42)
    (match (tried 41)
      [(Ok n) (= n 42)]
      [(Err _) false])
    (match (tried 50)
      [(Ok _) false]
      [(Err n) (= n 50)])))