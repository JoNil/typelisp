;; #11916: a nested field reached through a call returning `&mut`.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")

(define (getw [w : (&mut r W)]) : (&mut r W)
  w)

(defstruct O
  (w W)
  (n i64))

(define (geto [o : (&mut r O)]) : (&mut r O)
  o)

(define (main) : i64
  (begin
    (with-arena
      z
      (let
        [t (O (W (string.append "ab" "cd") 1) 2)]
        (set! g (replace! (geto (&mut t)).w.v "lit"))
        unit))
    (string.string-length (string.append g "x"))))