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
    [t : (Tuple E i64) (tuple E.B 3)]
    (match t
      [(tuple E.B n) n])))