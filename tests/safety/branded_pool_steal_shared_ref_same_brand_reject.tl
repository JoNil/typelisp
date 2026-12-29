;; Moving a non-Copy Vec out of (& r Vec) when r is also an arena brand must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (names (in r strings.Vec)))

(define (steal [home : (arena.Arena r)] [x : (& r strings.Vec)]) : (Pool r)
  (Pool (deref x)))

(define (main) : i64
  0)