;; #12864: `set!` on a non-owned view binder of nested-tagged handle type
;; passed through `in-arena` rejects with E0207 (matching 1-layer handles), not E0211.
(import stdlib.arena)

(defenum Slot
  (:lifetimes r)
  (Some (in r (in r (&mut r i64))))
  (None))

(defstruct Outer
  (:lifetimes r)
  (slot (Slot r)))

(define (bad
  [owner : (& (arena.Arena r))]
  [o : (& r (Outer r))]
  [other : (in r (in r (in r (&mut r i64))))]) : i64
  (match o.slot
    [(Slot.Some p)
      (let
        [q (in-arena owner p)]
        (set! q other)
        (deref q))]
    [(Slot.None) 0]))

(define (main) : i64
  0)