;; arena.phase requires a direct arena owner, not pool.home field.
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
    [ph (arena.phase pool.home)]
    (in-arena
      pool.home
      (strings.push-ref! (&mut pool.names) (string.append "a" "b")))
    (arena.rewind-safe! ph)
    (strings.len (& pool.names))))