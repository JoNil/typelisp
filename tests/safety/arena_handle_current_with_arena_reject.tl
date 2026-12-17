;; #11921: the `arena.current` handle of a `with-arena` body, stored by a callee, ends with that body.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (set! (deref k) (H (arena.current) 1)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-arena
      r
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))