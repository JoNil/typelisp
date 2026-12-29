;; Wrong brand r1 != r2 must be rejected when pushing into p2.names under p1.home.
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
    [h1 (arena.make)]
    [v1 (in-arena h1 (strings.new))]
    [p1 (Pool h1 v1)]
    [h2 (arena.make)]
    [v2 (in-arena h2 (strings.new))]
    [p2 (Pool h2 v2)]
    (in-arena
      p1.home
      (strings.push-ref! (&mut p2.names) (string.append "a" "b")))
    0))