(import stdlib.format)
(import stdlib.vector)
(import (vector.vector (Ptr i64) core) as pvec)

(define (main) : i64
  (let
    [v (pvec.new)]
    (format.format "{:?}" v))
  0)