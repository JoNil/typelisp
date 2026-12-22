;; Both checked contexts use the caller's imports. The deprecated bare
;; concatenation helpers remain available alongside the actual exports.
(import stdlib.string as s)
(import stdlib.string.int->string as render)

(define (accept [comptime n : i64]) : i64
  n)

(define (main) : i64
  (+
    (comptime (s.string-length (string-append "ab" (render 42))))
    (accept (s.>int (string-concat "3" "8")))))