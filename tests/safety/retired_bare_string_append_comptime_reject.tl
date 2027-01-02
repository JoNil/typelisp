;; The retired bare `string-append` spelling stays unbound inside comptime.
(define (main) : i64
  (comptime (length (string-append "ab" "cd"))))