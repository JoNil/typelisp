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
  (match (H E.B 3)
    [(fields [E.B e] n) n]))