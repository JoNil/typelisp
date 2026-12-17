;; #11921: a store of `arena.current` through a local reborrow of a `&mut` parameter.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (let
    [k2 (&mut (deref k))]
    (set! (deref k2) (H (arena.current) 1))))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))