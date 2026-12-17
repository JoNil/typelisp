;; #11921: an `arena.current` handle stored through a local reference to a local, then copied out through a parameter.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [x : (&mut H)] [a : H]) : unit
  (set! (deref x) a))

(define (f [o : (&mut H)]) : unit
  (let
    [k (H (arena.make) 0)]
    [r (&mut k)]
    (put r (H (arena.current) 1))
    (set! (deref o) k)))

(define (main) : i64
  (let
    [out (H (arena.make) 0)]
    (with-scratch (f (&mut out)))
    (string.string-length (in-arena out.a (string.append "ab" "cd")))))