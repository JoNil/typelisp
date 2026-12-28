(import stdlib.soa)

(define (release-fd [_fd : i32]) : unit
  unit)

(defstruct Handle
  (:cleanup close-handle)
  (fd i32 (:cleanup release-fd)))

(defstruct Outer
  (x f32)
  (inner Handle))

(import (soa.soa Outer) as outer_soa)

(define (main) : i64
  0)