;; A comptime argument must have its parameter's type.
(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (g true))