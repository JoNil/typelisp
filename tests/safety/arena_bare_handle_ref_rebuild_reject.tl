;; A new aggregate built from a handle read through a reference keeps the loan
;; (#11558).
(import stdlib.arena)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : Holder
  (Holder (arena.make) 1))

(define (stash [h : (& Holder)]) : unit
  (set! saved (Holder h.a 2)))

(define (main) : i64
  0)