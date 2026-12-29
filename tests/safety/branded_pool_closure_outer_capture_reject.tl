;; Closure capturing outer active-arena string called inside branded in-arena must be rejected.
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
    [f
      (lambda ([v : (&mut strings.Vec)]) : unit
        (strings.push-ref! v s))]
    (in-arena pool.home (f (&mut pool.names)))))

(define (main) : i64
  (let
    [home (arena.make)]
    [v (in-arena home (strings.new))]
    [pool (Pool home v)]
    (with-arena tmp (bad! (&mut pool)))
    0))