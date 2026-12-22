(import stdlib.iterator)

(define (f [x : i64]) : i64
  (for [i (iterator.range 0 2)]
    (set! x (% x 0)))
  x)

(define (main) : i64
  (f (- (- 0 9223372036854775807) 1)))