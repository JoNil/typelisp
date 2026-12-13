;; #11671: the arena is a `with-scratch` body.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    (with-scratch (f (&mut k)))
    42))