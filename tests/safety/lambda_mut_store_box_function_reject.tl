;; #11671: a plain function's store into a box field was missed for the same reason.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HB
  (b (Box String)))

(define (f [m : (&mut HB)]) : unit
  (set! (deref m.b) (string.append "ab" "cd")))

(define (main) : i64
  (let
    [k (HB (box ""))]
    (with-arena z (f (&mut k)))
    42))