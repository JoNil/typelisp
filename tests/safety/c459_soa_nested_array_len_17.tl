(import stdlib.soa)

(defstruct TooWide
  (vals (Array f32 17)))

(import (soa.soa TooWide) as bad_soa)

(define (main) : i64
  0)