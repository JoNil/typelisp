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
      [u : String r.text]
      [v : (in a String) r.text]
      [x : String t]
      [xs (array (string.copy (& x)) (string.copy (& u)) (string.copy (& v)))]
      (+
        39
        (string.string-length (& (array-ref xs 0)))
        (string.string-length (& (array-ref xs 1)))
        (string.string-length (& (array-ref xs 2)))))))