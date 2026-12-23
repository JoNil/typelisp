;; Returning a field of the item leaves the item partly moved at that exit.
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

(define (first) : Handle
  (begin
    (for [item (Items 2)]
      (return item.a))
    (Handle 5)))

(define (main) : i64
  (begin
    (close-handle (first))
    closed))