;; #11916: the same through a call returning `&mut`, inside with-scratch.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")

(define (getw [w : (&mut r W)]) : (&mut r W)
  w)

(define (main) : i64
  (begin
    (with-scratch
      (begin
        (set!
          g
          (let
            [t (W (string.append "ab" "cd") 1)]
            (replace! (getw (&mut t)).v "lit")))
        unit))
    (string.string-length (string.append g "x"))))