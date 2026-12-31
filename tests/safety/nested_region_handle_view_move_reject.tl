;; #12864: a view of a nested-tagged handle read through `& r` remains a view
;; and cannot be moved out as an owned `(&mut r i64)`.
(import stdlib.arena)

(defenum Slot
  (:lifetimes r)
  (Some (in r (in r (&mut r i64))))
  (None))

(defstruct Outer
  (:lifetimes r)
  (slot (Slot r)))

(define (exercise [_owner : (& (arena.Arena r))] [o : (& r (Outer r))]) : i64
  (match o.slot
    [(Slot.Some p)
      (let
        [q p]
        [alias : (&mut r i64) q]
        (deref alias))]
    [(Slot.None) 0]))

(define (main) : i64
  0)