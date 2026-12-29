;; String allocated in caller active arena before in-arena pool.home must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (bad! [pool : (&mut (Pool r))]) : unit
  (let
    [s (string.append "a" "b")]
    (in-arena pool.home (strings.push-ref! (&mut pool.names) s))))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool home v)]
    (with-arena tmp (bad! (&mut pool)))
    0))