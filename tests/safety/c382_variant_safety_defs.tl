;; Provider enums for the #12148 invalid cross-enum import fixture.
(defenum Slot
  (Full i64)
  (Empty))

(defenum Payload
  (Mk i64)
  (No))

(define (slot-value [s : Slot]) : i64
  (match s
    [(Full n) n]
    [(Empty) 0]))