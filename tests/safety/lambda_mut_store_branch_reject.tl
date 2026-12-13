;; #11671: the stored value comes out of one branch.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set!
          m.s
          (if (= m.n 1)
            (string.append "ab" "cd")
            "x")))]
    (with-arena z (f (&mut k)))
    42))