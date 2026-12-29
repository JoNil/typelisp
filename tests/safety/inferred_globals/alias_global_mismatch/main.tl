(import dep as m)

(defstruct P
  (x bool))

(define m
  (P true))
(define p : bool
  m.x)

(define (main) : i64
  (if p
    11
    12))