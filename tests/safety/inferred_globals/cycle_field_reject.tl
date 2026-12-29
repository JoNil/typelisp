;; Cycle through an own struct global's field when no module alias shadows it.
(defstruct P
  (x bool))

(define m
  (P
    (let
      [g
        (lambda ()
          p)]
      true)))
(define p
  m.x)

(define (main) : i64
  (if p
    1
    2))