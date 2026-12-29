;; Passing a branded field holding an external (&mut a Vec) directly must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Sneaky
  (:lifetimes a r)
  (home (arena.Arena r))
  (ext (in r (&mut a strings.Vec))))

(define (bad! [s : (&mut (Sneaky a r))]) : unit
  (in-arena s.home (strings.push-ref! s.ext (string.append "a" "b"))))

(define (main) : i64
  0)