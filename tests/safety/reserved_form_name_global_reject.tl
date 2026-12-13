;; A global value of function type cannot take a built-in form's name.
(define (sub-ten [x : i64]) : i64
  (- x 10))

(define neg
  sub-ten)

(define (main) : i64
  (+ 100 (neg 7)))