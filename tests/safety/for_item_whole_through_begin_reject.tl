;; Only a call argument that names the item takes it out of its scope's cleanup;
;; through `begin` it would be cleaned up twice.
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
      (close-pair
        (begin
          (set! closed 0)
          item)))
    closed))