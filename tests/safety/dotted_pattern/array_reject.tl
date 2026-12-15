(defenum E
  (A i64)
  (B))

(define (main) : i64
  (let
    [xs : (Array E 2) (array E.B (E.A 3))]
    (match xs
      [(array E.B _) 1])))