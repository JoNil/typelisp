(defstruct S
  (a i64)
  (b i64))

(defenum E
  (A i64)
  (B))

(defenum K
  (P E)
  (Q S))