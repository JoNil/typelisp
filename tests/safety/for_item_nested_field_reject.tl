;; A field of a field moved out leaves the item partly moved.
(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct Pair
  (:cleanup close-pair)
  (a Handle (:owned))
  (b Handle (:owned)))

(defstruct Outer
  (:cleanup close-outer)
  (pair Pair (:owned))
  (fd i64 (:cleanup close-fd)))

(defenum Step
  (:cleanup close-step)
  (Done)
  (Item Outer (:owned)))

(defstruct Items
  (left i64))

(define (into-iterator [items : Items]) : Items
  items)

(define (into-next [items : (&mut i Items)]) : Step
  (if (> items.left 0)
    (begin
      (set! items.left (- items.left 1))
      (Step.Item (Outer (Pair (Handle 1) (Handle 10)) 100)))
    (Step.Done)))

(define (main) : i64
  (begin
    (for [item (Items 2)]
      (close-handle item.pair.a))
    closed))