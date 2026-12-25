(import stdlib.soa)

(defstruct ViewField
  (view f32))

(defstruct ClashView
  (a ViewField)
  (a-view f32))

(import (soa.soa ClashView) as clash_soa)

(define (main) : i64
  0)