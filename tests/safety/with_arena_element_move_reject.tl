(import stdlib.string)

(define (main) : i64
  (with-arena
    a
    (let
      [w (array (string.copy "x"))]
      [r (& w)]
      [t (array-ref r 0)]
      [xs (array (string.copy (& t)))]
      (string.string-length (& (array-ref xs 0))))))