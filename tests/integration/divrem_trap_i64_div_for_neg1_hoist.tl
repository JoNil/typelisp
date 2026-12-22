(import stdlib.iterator)

(define (f [x : i64]) : i64
  (let
    [acc : i64 x]
    (for [i (iterator.range 0 2)]
      (set! acc (/ x -1)))
    acc))

(define (main) : i64
  (f (- (- 0 9223372036854775807) 1)))