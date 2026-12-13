;; #11671: the contents of a box field.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HB
  (b (Box String)))

(define (main) : i64
  (let
    [k (HB (box ""))]
    [f
      (lambda ([m : (&mut HB)]) : unit
        (set! (deref m.b) (string.append "ab" "cd")))]
    (with-arena z (f (&mut k)))
    42))