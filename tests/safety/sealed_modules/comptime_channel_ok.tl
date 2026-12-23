;; #12626: the same beside a generated channel.
(import stdlib.sync)
(import (sync.channel i64) as made)

(define (triple [comptime n : i64]) : i64
  (* 3 n))

(define (main) : i64
  (triple 14))