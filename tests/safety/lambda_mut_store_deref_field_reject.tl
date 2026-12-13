;; #11671: the same store through an explicit dereference.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! (deref m).s (string.append "ab" "cd")))]
    (with-arena z (f (&mut k)))
    (let
      [w (string.append "zz" "yy")]
      (if (string.eq (& k.s) "abcd")
        42
        (string.string-length w)))))