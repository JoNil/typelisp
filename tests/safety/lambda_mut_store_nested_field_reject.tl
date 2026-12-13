;; #11671: a field of a struct field.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HH
  (h HS)
  (n i64))

(define (main) : i64
  (let
    [k (HH (HS "" 1) 1)]
    [f
      (lambda ([m : (&mut HH)]) : unit
        (set! m.h.s (string.append "ab" "cd")))]
    (with-arena z (f (&mut k)))
    42))