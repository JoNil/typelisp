;; #11653: a callee pushes content of an arena onto a vector.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct HS
  (s String)
  (n i64))

(define (mv [s : (&mut HS)] [d : (&mut strings.Vec)]) : unit
  (strings.push-ref! d (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [v (strings.new)]
    (mv (&mut h) (&mut v))
    (arena.destroy-safe! o)
    (string.string-length (string.append (strings.get (& v) 0 "") "x"))))