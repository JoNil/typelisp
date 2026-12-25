(import stdlib.soa)

(defstruct LeafC
  (c f32))

(defstruct LeafBC
  (b-c f32))

(defstruct ClashDeep
  (a-b LeafC)
  (a LeafBC))

(import (soa.soa ClashDeep) as clash_soa)

(define (main) : i64
  0)