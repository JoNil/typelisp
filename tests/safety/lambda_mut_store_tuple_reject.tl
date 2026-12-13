;; #11671: a tuple element.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HT
  (t (Tuple String i64)))

(define (main) : i64
  (let
    [k (HT (tuple "" 1))]
    [f
      (lambda ([m : (&mut HT)]) : unit
        (set! (tuple-ref m.t 0) (string.append "ab" "cd")))]
    (with-arena z (f (&mut k)))
    42))