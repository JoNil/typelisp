(import gen)

(defenum F
  (B))

(defenum K
  (P F))

(define (main) : i64
  (match (K.P F.B)
    [(K.P gen.E.B) 1]
    [_ 2]))