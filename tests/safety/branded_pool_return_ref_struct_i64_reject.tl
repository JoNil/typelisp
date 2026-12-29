;; Returning a reference-holding struct borrowing a local i64 must be rejected.
(import stdlib.arena)

(defstruct RefBox
  (:lifetimes a)
  (p (& a i64)))

(define (bad-box [home : (arena.Arena r)]) : (RefBox r)
  (let
    [x : i64 1]
    (RefBox (& x))))

(define (main) : i64
  0)