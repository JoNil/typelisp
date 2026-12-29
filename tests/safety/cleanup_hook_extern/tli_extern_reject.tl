;; A :cleanup hook cannot name an unsafe extern loaded across a .tli boundary
;; (#12885).
(import stdlib.arena as a)

(defstruct Handle
  (:cleanup close-handle)
  (mark i64 (:cleanup a/tl_region_reset)))

(define (main) : i64
  0)