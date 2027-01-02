;; Both checked contexts use the caller's imports.
(import stdlib.string as s)
(import stdlib.string.int->string as render)

(define (accept [comptime n : i64]) : i64
  n)

(define (f) : i64
  (+
    (comptime (s.string-length (s.append "ab" (render 42))))
    (accept (s.>int (s.concat "3" "8")))))