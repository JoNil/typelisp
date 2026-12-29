;; Branded field holding an external (&mut a Vec) must not be exempted via deref.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Sneaky
  (:lifetimes a r)
  (home (arena.Arena r))
  (ext (in r (&mut a strings.Vec))))

(define (bad! [s : (&mut (Sneaky a r))]) : unit
  (in-arena
    s.home
    (strings.push-ref! (&mut (deref s.ext)) (string.append "a" "b"))))

(define (main) : i64
  0)