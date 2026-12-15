;; checked_size.size-abort takes a String. A borrowed str is rejected.
(import stdlib.checked_size)

(define (fail [message : (& r str)]) : i64
  (checked_size.size-abort message))

(define (main) : i64
  (fail "borrowed\n"))