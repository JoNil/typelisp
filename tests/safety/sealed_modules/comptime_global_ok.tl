;; #12626: a global whose value specialization rewrites, generated and by hand.
(import comptime_global_lib)
(import (comptime_global_lib.generate) as made)

(define own : i64
  (comptime_global_lib.twice 5))

(define (main) : i64
  (+ (made.use) made.base made.plain own))