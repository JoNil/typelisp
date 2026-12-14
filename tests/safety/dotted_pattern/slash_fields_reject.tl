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
  (match (S 1 2)
    [(fields [x/y a] b) b]))