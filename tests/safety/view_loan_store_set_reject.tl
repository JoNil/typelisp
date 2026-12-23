;; #10693: a `&mut` stored into a field of a match view lands in the viewed
;; memory, so what it borrows stays borrowed.
(import stdlib.arena)

(defstruct Holder
  (:lifetimes r)
  (ptr (&mut r i64)))

(defstruct Pay
  (:lifetimes r)
  (n i64)
  (inner (Holder r)))

(defenum Slot
  (:lifetimes r)
  (Some (Pay r))
  (Ref (&mut r i64))
  (None))

(defstruct Outer
  (:lifetimes r)
  (slot (Slot r)))

(define (mk-cell [a : (& (arena.Arena r))] [v : i64]) : (&mut r i64)
  (let
    [b (in-arena a (box v))]
    (&mut (deref b))))

(define (ex
  [a : (& (arena.Arena r))]
  [om : (&mut r (Outer r))]
  [hv : (&mut r i64)]
  [c : bool]) : i64
  (let
    [k : (&mut r i64) (mk-cell a 1)]
    (match om.slot
      [(Slot.Some p) (set! p.inner.ptr (&mut (deref k)))]
      [_ unit])
    (set! (deref k) 2)
    0))

(define (main) : i64
  0)