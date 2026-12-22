;; The deprecated bare spelling isn't an export of stdlib.string.
(import stdlib.string)

(define (main) : i64
  (comptime (length (string.string-append "a" "b"))))