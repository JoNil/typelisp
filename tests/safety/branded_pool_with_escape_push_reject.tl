;; with-escape rewinds pool.home to scratch, so pushing into pool.names must be rejected.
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
    [_ : i64
      (with-escape
        pool.home
        (in-arena
          pool.home
          (strings.push-ref! (&mut pool.names) (string.append "a" "b")))
        0)]
    unit))

(define (main) : i64
  0)