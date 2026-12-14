(defenum E
  (A i64)
  (B))

(defenum K
  (P E)
  (Q i64))

(defstruct S
  (a i64)
  (b i64))

(define (main) : i64
  (match (K.Q 5)
    [(K.Q a/b) 3]
    [_ 2]))