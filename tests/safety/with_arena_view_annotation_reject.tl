(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (main) : i64
  (with-arena
    a
    (let
      [w (Wrapped (string.copy "x"))]
      [r : (& a Wrapped) (& a w)]
      [t : i64 r.text]
      t)))