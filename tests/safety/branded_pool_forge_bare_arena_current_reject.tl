;; Forging a branded Pool from bare (arena.current) inside with-arena must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (main) : i64
  (with-arena
    tmp
    (let
      [h (arena.current)]
      [v (strings.new)]
      [p (Pool h v)]
      (strings.len (& p.names)))))