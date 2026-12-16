;; #11916: replace! of a field reached through a call returning `&mut` to a
;; struct allocated inside with-arena yields a value of that arena.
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
    (with-arena
      z
      (let
        [t (W (string.append "ab" "cd") 1)]
        (set! g (replace! (getw (&mut t)).v "lit"))
        unit))
    (string.string-length (string.append g "x"))))