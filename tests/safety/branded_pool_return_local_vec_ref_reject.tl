;; Returning a borrow of a local arena-allocated Vec as (& r Vec) must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(define (bad-ref [home : (arena.Arena r)]) : (& r strings.Vec)
  (let
    [v (in-arena home (strings.new))]
    (& v)))

(define (main) : i64
  0)