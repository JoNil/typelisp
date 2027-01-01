(import stdlib.text_buf)

(define (kept [buf : text_buf.TextBuf]) : text_buf.TextBuf
  buf)

(define (pad [comptime n : i64] [x : i64]) : i64
  (+ x n))