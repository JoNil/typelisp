;; A renamed payload constructor of the imported Payload enum does not satisfy
;; an expected Slot.
(import c382_variant_safety_defs.Mk as make-p)
(import c382_variant_safety_defs.slot-value)

(define (main) : i64
  (slot-value (make-p 35)))