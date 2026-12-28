;; The call is typed with the stdlib signature: this segfaulted (#12843).
(import stdlib.string)

(define (string-append [_a : i64] [_b : i64]) : i64
  5)

(define (main) : i64
  (string.append 1 2))