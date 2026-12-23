;; The builtin length is not a member of stdlib.string.
(import stdlib.string)

(define (main) : i64
  (comptime (string.length "abc")))