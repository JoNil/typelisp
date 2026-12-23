;; #12626: the same beside a generated thread handle.
(import stdlib.thread)
(import (thread.handle i64) as made)

(define (triple [comptime n : i64]) : i64
  (* 3 n))

(define (main) : i64
  (triple 14))