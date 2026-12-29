;; Pushing into pool.names directly inside with-arena tmp must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool home v)]
    (with-arena
      tmp
      (strings.push-ref! (&mut pool.names) (string.append "a" "b")))
    0))