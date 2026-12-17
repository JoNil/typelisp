;; #11921: the packed tuple of a `&mut` and `arena.current` bound to a local first.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [t : (Tuple (&mut H) arena.Arena)]) : unit
  (set! (deref (tuple-ref t 0)) (H (tuple-ref t 1) 1)))

(define (cur [k : (&mut H)]) : unit
  (let
    [t (tuple k (arena.current))]
    (put t)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-arena
      r
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))