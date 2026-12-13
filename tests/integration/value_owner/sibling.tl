(define (shift [x : i64]) : i64
  (+ x 41))

;; Spliced into the caller, whose own `shift` is another function.
(define (nested [x : i64]) : i64
  (shift x))