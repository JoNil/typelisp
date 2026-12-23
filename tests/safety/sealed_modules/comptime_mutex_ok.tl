;; #12626: the same beside a generated mutex.
(import stdlib.sync)
(import (sync.mutex i64) as made)

(define (triple [comptime n : i64]) : i64
  (* 3 n))

(define (main) : i64
  (triple 14))