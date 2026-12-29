;; Returning a reference-holding struct borrowing a local String must be rejected.
(import stdlib.arena)
(import stdlib.string)

(defstruct RefBox
  (:lifetimes a)
  (p (& a String)))

(define (bad-box [home : (arena.Arena r)]) : (RefBox r)
  (let
    [s (in-arena home (string.append "a" "b"))]
    (RefBox (& s))))

(define (main) : i64
  0)