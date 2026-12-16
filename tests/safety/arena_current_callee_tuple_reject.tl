;; #11921: the active arena's handle stored through `&mut` out of a local tuple.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (let
    [t (tuple (arena.current) 1)]
    (set! (deref k) (H (tuple-ref t 0) 1))))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))