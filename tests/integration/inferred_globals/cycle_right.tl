(import cycle_left.left-base)
(import cycle_left.left as other)

(defenum Side
  (Payload i64)
  (Empty))

(define (right-base) : i64
  2)

(define right-inferred
  (Payload (left-base)))
(define other-copy
  other)