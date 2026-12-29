;; Global store inside branded in-arena must still be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(define G : String
  "")

(define (save-g! [s : String]) : unit
  (set! G s))

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (bad! [pool : (&mut (Pool r))]) : unit
  (in-arena pool.home (save-g! (string.append "a" "b"))))

(define (main) : i64
  0)