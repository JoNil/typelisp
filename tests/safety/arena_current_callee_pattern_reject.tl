;; #11921: the active arena's handle stored through `&mut` from a pattern
;; binding.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(defenum E
  (A arena.Arena)
  (B))

(define (cur [k : (&mut H)]) : unit
  (match (A (arena.current))
    [(A h) (set! (deref k) (H h 1))]
    [(B) unit]))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))