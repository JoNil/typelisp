;; A `for` item with a field moved out would be cleaned up whole, the field twice
;; (#12698).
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

(defenum Step
  (:cleanup close-step)
  (Done)
  (Item Pair (:owned)))

(defstruct Items
  (left i64))

(define (into-iterator [items : Items]) : Items
  items)

(define (into-next [items : (&mut i Items)]) : Step
  (if (> items.left 0)
    (begin
      (set! items.left (- items.left 1))
      (Step.Item (Pair (Handle 1) (Handle 10))))
    (Step.Done)))

(define (main) : i64
  (begin
    (for [item (Items 2)]
      (let
        [a item.a]
        (close-handle a)))
    closed))