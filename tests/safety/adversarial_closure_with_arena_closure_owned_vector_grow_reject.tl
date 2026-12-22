;; A closure growing the vector it captured by `&mut` is called inside with-arena.
(import stdlib.iterator)
(import stdlib.arena)
(import stdlib.vector)
(import (vector.vector i64) as iv)

(define (grow [v : (&mut iv.Vec)]) : i64
  (let
    [f
      (lambda () : i64
        (for [i (iterator.range 0 100)]
          (iv.push-ref! v 42))
        (iv.get v 0 -1))]
    (with-arena p (f))
    (with-arena q (f))
    (f)))

(define (main) : i64
  (let
    [v : iv.Vec (iv.new)]
    (grow (&mut v))))