;; Borrowing a branded field holding an external (&mut a Vec) must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Sneaky
  (:lifetimes a r)
  (home (arena.Arena r))
  (ext (in r (&mut a strings.Vec))))

(define (push2! [r : (&mut (&mut a strings.Vec))]) : unit
  (strings.push-ref! (deref r) (string.append "a" "b")))

(define (bad! [s : (&mut (Sneaky a r))]) : unit
  (in-arena s.home (push2! (&mut s.ext))))

(define (main) : i64
  0)