;; #12626: a comptime function that uses the generated vector itself.
(import stdlib.vector)
(import (vector.vector i64) as made)

(define (filled [comptime n : i64]) : i64
  (let
    [v : made.Vec (made.new)]
    (made.push! v n)
    (made.push! v 2)
    (+ (made.get (& v) 0 0) (made.len (& v)))))

(define (main) : i64
  (filled 40))