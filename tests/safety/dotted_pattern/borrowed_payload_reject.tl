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
  (let
    [k : K (K.P (E.A 1))]
    (match (& k)
      [(K.P E.A) 1]
      [_ 2])))