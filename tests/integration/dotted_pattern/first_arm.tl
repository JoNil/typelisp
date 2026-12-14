(defenum E
  (A i64)
  (B))

(defenum K
  (P E))

(define (main) : i64
  (match (K.P (E.A 1))
    [(K.P E.B) 1]
    [_ 42]))