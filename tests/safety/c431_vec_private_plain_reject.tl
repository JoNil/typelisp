;; #12626: a plain Vec zeroes its public slots, so an element with a private
;; field of another module stays out: safe code could read a forged zero value.
(import stdlib.vector)
(import c431_private_element as element)
(import (vector.vector element.Gauge core) as gauges)

(define (main) : i64
  (let
    [v : gauges.Vec (gauges.new)]
    (gauges.push! v (element.gauge 21))
    (gauges.len (& v))))