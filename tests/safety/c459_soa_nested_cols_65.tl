(import stdlib.soa)

(defstruct Vec4
  (x f32)
  (y f32)
  (z f32)
  (w f32))

(defstruct Cols65
  (items (Array Vec4 16))
  (extra f32))

(import (soa.soa Cols65) as bad_soa)

(define (main) : i64
  0)