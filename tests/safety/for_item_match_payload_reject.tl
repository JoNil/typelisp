;; A `match` arm that moves a payload out of the item leaves it partly moved.
(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defenum Entry
  (:cleanup close-entry)
  (Empty)
  (Open Handle (:owned)))

(defenum Step
  (:cleanup close-step)
  (Done)
  (Item Entry (:owned)))

(defstruct Items
  (left i64))

(define (into-iterator [items : Items]) : Items
  items)

(define (into-next [items : (&mut i Items)]) : Step
  (if (> items.left 0)
    (begin
      (set! items.left (- items.left 1))
      (Step.Item (Entry.Open (Handle 1))))
    (Step.Done)))

(define (main) : i64
  (begin
    (for [item (Items 2)]
      (match item
        [(Entry.Empty) unit]
        [(Entry.Open handle) (close-handle handle)]))
    closed))