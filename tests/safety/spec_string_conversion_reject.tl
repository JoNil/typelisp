;; A module import alone does not bind bare int->string.
(import stdlib.string)

(define (accept [comptime n : i64]) : i64
  n)

(define (main) : i64
  (accept (string.string-length (int->string 42))))