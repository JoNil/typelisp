;; A :cleanup hook cannot name an unqualified-imported unsafe extern loaded
;; across a .tli boundary (#12885).
(import stdlib.arena.tl_region_reset)

(defstruct Handle
  (:cleanup close-handle)
  (mark i64 (:cleanup tl_region_reset)))

(define (main) : i64
  0)