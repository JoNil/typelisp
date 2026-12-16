;; #11653: content a callee returns from a phase ends at its rewind.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.phase o)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (steal (&mut h))]
    (arena.rewind-safe! p)
    (string.string-length (string.append t "x"))))