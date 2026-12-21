;; A u64 comptime value at or above 2^63 is substituted at its type.
(define (g [comptime n : u64]) : i64
  (if (= (shr n 63) (ann 1 : u64))
    42
    1))

(define (main) : i64
  (g (ann 9223372036854775808 : u64)))