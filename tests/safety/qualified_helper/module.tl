;; A module that owns the helper spellings; `user/calls.tl` calls stdlib.string.
(import stdlib.string)

(define (string-append [a : i64] [b : i64]) : i64
  (- a b))

(define (joined-size) : i64
  (string.string-length (string.append "abc" "defg")))

(define (own) : i64
  (string-append 40 5))