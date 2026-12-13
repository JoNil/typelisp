;; #11671: the arena is an `in-arena` target destroyed afterwards.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [a (arena.make)]
    [k (HS "" 1)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    (in-arena a (f (&mut k)))
    (arena.destroy-safe! a)
    k.n))