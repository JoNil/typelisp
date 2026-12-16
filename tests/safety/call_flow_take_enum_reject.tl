;; #11653: a callee returns content of an arena in an enum.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defenum Op
  (No)
  (Yes String))

(define (steal [s : (&mut HS)]) : Op
  (Yes (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (steal (&mut h))]
    (arena.destroy-safe! o)
    (match t
      [(Yes s) (string.string-length (string.append s "x"))]
      [(No) 0])))