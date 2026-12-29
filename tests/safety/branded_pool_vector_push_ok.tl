;; #12869 repro 1: branded pool pushes into its own vector inside nested with-arena.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (store! [pool : (&mut (Pool r))]) : unit
  (in-arena
    pool.home
    (strings.push-ref! (&mut pool.names) (string.append "a" "b"))))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool home v)]
    (with-arena tmp (store! (&mut pool)))
    (if (and
      (= (strings.len (& pool.names)) 1)
      (string-eq (strings.get (& pool.names) 0 "") "ab"))
      42
      1)))