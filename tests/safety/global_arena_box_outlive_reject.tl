;; #12823: a value of an arena that ends may not stay in a global box in another
;; arena, as it may not in a plain global box.
(import stdlib.arena)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct Slot
  (h Holder)
  (n i64))

(define g-owner
  (arena.make-atomic))
(define slot
  (in-arena g-owner (box (Slot (Holder (arena.make) 1) 1))))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (outlive-set) : unit
  (let
    [o (arena.make)]
    (set! (deref slot).h (hold o))
    (arena.destroy-safe! o)))

(define (outlive-replace) : unit
  (let
    [o (arena.make)]
    (let
      [_old (replace! (deref slot).h (hold o))]
      unit)
    (arena.destroy-safe! o)))

(define (outlive-named) : unit
  (let
    [o (arena.make)]
    (let
      [s (&mut (deref slot))]
      (set! s.h (hold o)))
    (arena.destroy-safe! o)))

(define nested-slot
  (in-arena g-owner (box (box (Slot (Holder (arena.make) 1) 1)))))

(define (outlive-nested) : unit
  (let
    [o (arena.make)]
    (set! (deref (deref nested-slot)).h (hold o))
    (arena.destroy-safe! o)))

(define (main) : i64
  0)