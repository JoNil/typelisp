(defenum E
  (A i64)
  (B))

(defenum K
  (P E)
  (Q i64))

(defstruct H
  (e E)
  (n i64))

(define (main) : i64
  (match (K.P (E.A 1))
    [(K.P E.B) 1]
    [(K.Q _) 2]))