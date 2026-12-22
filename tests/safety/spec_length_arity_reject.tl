(define (accept [comptime n : i64]) : i64
  n)

(define (main) : i64
  (accept (length "a" "b")))