;; #11668: a callee pushes what it allocates in a phase onto an outer vector.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (mk) : String
  (string.append "ab" "cd"))

(define (push! [v : (&mut strings.Vec)]) : unit
  (strings.push-ref! v (mk)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [p (arena.phase o)]
    [v (strings.new)]
    (in-arena h.a (push! (&mut v)))
    (arena.rewind-safe! p)
    (string.string-length (string.append (strings.get (& v) 0 "") "x"))))