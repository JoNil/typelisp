;; A user `length` is never folded as the builtin in a comptime argument.
(define (length [_x : String]) : i64
  42)

(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (g (length "abcd")))