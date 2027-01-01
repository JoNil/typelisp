(import stdlib.text_buf)

(define (pad [comptime n : i64] [x : i64]) : i64
  (+ x n))
