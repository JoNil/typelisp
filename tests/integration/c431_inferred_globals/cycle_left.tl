;; `cycle_left` and `cycle_right` import each other, so whichever loads first
;; imports a global whose type the other has yet to infer.
(import cycle_right.*)

(define (left-base) : i64
  40)

(define left
  (right-base))
(define left-type-only
  right-inferred)