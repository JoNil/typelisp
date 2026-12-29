;; Branching between an outer string and an in-arena string before push-ref! must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (bad! [pool : (&mut (Pool r))] [flag : bool]) : unit
  (let
    [outer (string.append "a" "b")]
    (in-arena
      pool.home
      (let
        [x : String
          (if flag
            outer
            (string.append "c" "d"))]
        (strings.push-ref! (&mut pool.names) x)))))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool home v)]
    (with-arena tmp (bad! (&mut pool) true))
    0))