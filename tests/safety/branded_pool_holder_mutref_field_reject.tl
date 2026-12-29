;; Branded field (in r (Holder a)) reaching an external (&mut a Vec) must be rejected.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Holder
  (:lifetimes a)
  (v (&mut a strings.Vec)))

(defstruct Sneaky
  (:lifetimes a r)
  (home (arena.Arena r))
  (h (in r (Holder a))))

(define (fill! [h : (&mut (Holder a))]) : unit
  (strings.push-ref! h.v (string.append "a" "b")))

(define (bad! [s : (&mut (Sneaky a r))]) : unit
  (in-arena s.home (fill! (&mut s.h))))

(define (main) : i64
  0)