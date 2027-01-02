;; The retired bare `string-append` spelling stays unbound in specialization.
(define (accept [comptime n : i64]) : i64
  n)

(define (main) : i64
  (accept (length (string-append "ab" "cd"))))