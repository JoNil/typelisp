;; #12626: a Vec holds a cleanup-owning struct with a private field of another
;; module and cleans each element once.
(import stdlib.vector)
(import c431_private_element as element)
(import (vector.vector element.Owner) as owners)

(define (main) : i64
  (let
    [v : owners.Vec (owners.new)]
    (owners.push! v (element.own 20))
    (owners.push! v (element.own 1))
    (let
      [view (owners.view (& v))]
      [first : i64 (element.raw (& (array-ref view 0)))]
      [before : i64 (element.count)]
      (owners.cleanup-vec v)
      (+ first before (element.count) 1))))