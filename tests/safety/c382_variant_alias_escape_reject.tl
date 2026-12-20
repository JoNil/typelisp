(import c382_variant_safety_defs.Slot)
(import c382_variant_safety_defs.Empty as absent)

(define (keep [slot : (& Slot)]) : (& Slot)
  slot)

(define (main) : i64
  (match (keep (& absent))
    [(Empty) 42]
    [_ 1]))