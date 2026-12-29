;; Unbranded vector field in a branded pool must be rejected under in-arena pool.home.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (other strings.Vec))

(define (bad! [pool : (&mut (Pool r))]) : unit
  (in-arena
    pool.home
    (strings.push-ref! (&mut pool.other) (string.append "a" "b"))))

(define (main) : i64
  0)