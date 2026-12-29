;; Unbranded tuple element next to a branded tuple element must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (pair (Tuple (in r strings.Vec) strings.Vec)))

(define (bad! [pool : (&mut (Pool r))]) : unit
  (in-arena
    pool.home
    (strings.push-ref! (&mut (tuple-ref pool.pair 1)) (string.append "a" "b"))))

(define (main) : i64
  0)