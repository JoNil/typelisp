;; #12626: a comptime function beside a generated vector: the program is checked
;; again after specialization, and the vector is still the stdlib's.
(import stdlib.vector)
(import (vector.vector i64) as made)

(define (triple [comptime n : i64]) : i64
  (* 3 n))

(define (main) : i64
  (let
    [v : made.Vec (made.new)]
    (+ (triple 14) (made.len (& v)))))