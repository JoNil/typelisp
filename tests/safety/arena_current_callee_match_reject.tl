;; #11921: the active arena's handle stored through `&mut` from a match arm.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(defenum E
  (A arena.Arena)
  (B))

(define (cur [k : (&mut H)]) : unit
  (set!
    (deref k)
    (H
      (match (B)
        [(A q) q]
        [(B) (arena.current)])
      1)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))