(define (accept [comptime n : i64]) : i64
  n)

(define (f) : i64
  (accept (string-length "abcd")))