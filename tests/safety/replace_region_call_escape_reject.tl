;; #11916: the same through a call returning `&mut`, inside with-escape.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")

(define (getw [w : (&mut r W)]) : (&mut r W)
  w)

(defstruct AH
  (a arena.Arena)
  (n i64))

(define (mks [o : arena.Arena]) : String
  (let
    [h (AH o 1)]
    (in-arena h.a (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o : arena.Arena (arena.make)]
    (with-escape
      o
      (begin
        (set!
          g
          (let
            [t (W (mks o) 1)]
            (replace! (getw (&mut t)).v "lit")))
        unit))
    (string.string-length (string.append g "x"))))