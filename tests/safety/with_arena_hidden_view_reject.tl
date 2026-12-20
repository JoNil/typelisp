(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (length-of [r : (& Wrapped)]) : i64
  (with-arena
    a
    (let
      [t : String r.text]
      (string.string-length (& t)))))