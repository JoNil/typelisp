(import stdlib.soa)

(defstruct Big
  (m (Array (Array f32 16) 16)))

(import (soa.soa Big) as bad_soa)

(define (main) : i64
  0)