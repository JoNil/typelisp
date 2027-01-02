(import stdlib.format)
(import stdlib.vector)
(import (vector.vector (-> i64 i64) core) as fvec)

(define (main) : i64
  (let
    [v (fvec.new)]
    (format.format "{:?}" v))
  0)