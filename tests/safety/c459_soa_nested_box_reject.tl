(import stdlib.soa)

(defstruct InnerBox
  (b (Box i64)))

(defstruct Outer
  (inner InnerBox))

(import (soa.soa Outer) as outer_soa)

(define (main) : i64
  0)