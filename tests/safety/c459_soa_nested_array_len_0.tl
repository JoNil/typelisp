(import stdlib.soa)

(defstruct ZeroArr
  (vals (Array f32 0)))

(import (soa.soa ZeroArr) as bad_soa)

(define (main) : i64
  0)