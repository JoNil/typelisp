;; Active arena.phase on home must reject pushing into pool.names before rewind.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (names (in r strings.Vec)))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool v)]
    [ph (arena.phase home)]
    (in-arena
      home
      (strings.push-ref! (&mut pool.names) (string.append "a" "b")))
    (arena.rewind-safe! ph)
    (strings.len (& pool.names))))