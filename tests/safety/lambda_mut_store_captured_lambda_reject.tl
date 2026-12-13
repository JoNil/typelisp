;; #11671: the lambda calls a captured lambda that stores.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [g
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (g m))]
    (with-arena z (f (&mut k)))
    42))