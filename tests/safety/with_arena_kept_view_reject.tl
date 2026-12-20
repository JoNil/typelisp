(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (main) : i64
  (with-arena
    a
    (let
      [w (Wrapped (string.copy "x"))]
      [r : (& a Wrapped) (& a w)]
      [t r.text]
      [xs (array t)]
      (string.string-length (& (array-ref xs 0))))))