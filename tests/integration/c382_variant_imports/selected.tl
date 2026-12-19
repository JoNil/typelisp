;; A selected enum type import supplies qualified constructors without a full
;; module import (#11740).
(import c382_variant_defs.Slot)

(define (main) : i64
  (cond
    [(!=
        (match (Slot.Full 35)
          [(Slot.Full n) n]
          [_ 1])
        35)
      1]
    [(!=
        (match Slot.Empty
          [(Slot.Empty) 7]
          [_ 2])
        7)
      2]
    [else 42]))