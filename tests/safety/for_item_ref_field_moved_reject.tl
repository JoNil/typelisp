;; The cleanup hook of a moved `&mut` field would write through it behind the
;; checker, under a live borrow of its referent (#12698).
(defstruct Text
  (b (Box i64))
  (x i64)
  (y i64))

(defenum Slot
  (Boxed Text)
  (Raw i64 i64 i64))

(defstruct Cell
  (slot Slot)
  (z i64))

(define (scribble [cell : (&mut Cell)]) : unit
  (set! cell.slot (Slot.Raw 1234567 1 1)))

(defstruct View
  (:lifetimes r)
  (:cleanup close-view)
  (cell (&mut r Cell) (:cleanup scribble)))

(defenum Step
  (:lifetimes r)
  (:cleanup close-step)
  (Done)
  (Item (View r) (:owned)))

(defenum Rest
  (:lifetimes r)
  (Empty)
  (Full (&mut r Cell)))

(defstruct Items
  (:lifetimes r)
  (rest (Rest r)))

(define (into-iterator [items : (Items r)]) : (Items r)
  items)

(define (into-next [items : (&mut i (Items r))]) : (Step r)
  (match (replace! items.rest (Rest.Empty))
    [(Rest.Empty) (Step.Done)]
    [(Rest.Full cell) (Step.Item (View cell))]))

(define (main) : i64
  (let
    [cell (Cell (Slot.Boxed (Text (box 7) 1 2)) 1)]
    [other (Text (box 1) 1 1)]
    [text (& other)]
    (for [item (Items (Rest.Full (&mut cell)))]
      (let
        [taken item.cell]
        (match (& taken.slot)
          [(Slot.Boxed inner) (set! text inner)]
          [(Slot.Raw _ _ _) unit])))
    (deref text.b)))