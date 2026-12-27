;; Forged negative `Soa.len` must still trap in `get` instead of wrapping to u64::MAX.
(import stdlib.soa)

(defstruct Point
  (x f32)
  (y f32)
  (kind u32))

(import (soa.soa Point) as point_soa)

(define (main) : i64
  (let
    [points : point_soa.Soa (point_soa.new)]
    (set! points.len -1)
    (cast (point_soa.get (& points) 0).kind : i64)))