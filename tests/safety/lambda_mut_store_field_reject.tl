;; #11671: the field store of the issue.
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
    (with-arena z (f (&mut k)))
    (let
      [w (string.append "zz" "yy")]
      (if (string.eq (& k.s) "abcd")
        42
        (string.string-length w)))))