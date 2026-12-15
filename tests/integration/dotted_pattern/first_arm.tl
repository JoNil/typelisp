;; A dotted name without parentheses in a payload position is the nullary
;; variant it names, so a value that is another variant takes the next arm
;; (#11753).
(defenum E
  (A i64)
  (B))

(defenum K
  (P E))

(define (main) : i64
  (+
    (match (K.P (E.A 1))
      [(K.P E.B) 100]
      [_ 40])
    (match (K.P (E.B))
      [(K.P E.B) 2]
      [_ 200])))