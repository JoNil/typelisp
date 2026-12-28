(import stdlib.soa)

(defstruct Inner
  (name String))

(defstruct Outer
  (x f32)
  (inner Inner))

(import (soa.soa Outer) as outer_soa)

(define (main) : i64
  0)