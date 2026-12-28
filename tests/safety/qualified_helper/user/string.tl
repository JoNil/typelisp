;; A user module with the stdlib module's name.
(define (append [a : i64] [b : i64] [c : i64]) : i64
  (+ (* a b) c))