(import stdlib.format)
(import stdlib.vector)
(import (vector.vector (Ptr i64) core) as pvec)

(define (main) : i64
  (let
    [v (pvec.new)]
    [args (format.args "{:?}" v)]
    (string-length (format.format args))))