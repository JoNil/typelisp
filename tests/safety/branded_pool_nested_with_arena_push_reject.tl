;; Nested with-arena inside in-arena pool.home must not inherit the branded exemption.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec)))

(define (bad! [pool : (&mut (Pool r))]) : unit
  (in-arena
    pool.home
    (with-arena
      tmp
      (strings.push-ref! (&mut pool.names) (string.append "a" "b")))))

(define (main) : i64
  0)