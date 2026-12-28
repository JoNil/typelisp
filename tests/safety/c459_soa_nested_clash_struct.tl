(import stdlib.soa)

(defstruct Pos
  (x f32))

(defstruct Clash
  (pos Pos)
  (pos-x f32))

(import (soa.soa Clash) as clash_soa)

(define (main) : i64
  0)