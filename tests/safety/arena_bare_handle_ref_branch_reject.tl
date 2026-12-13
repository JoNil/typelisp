;; A branch result holding a handle read through a reference keeps the loan
;; (#11558).
(import stdlib.arena)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : arena.Arena
  (arena.make))

(define (stash [h : (& Holder)] [borrow? : bool]) : unit
  (set!
    saved
    (if borrow?
      h.a
      (arena.make))))

(define (main) : i64
  0)