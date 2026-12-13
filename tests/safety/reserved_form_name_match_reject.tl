;; A top-level binder of a function value cannot take a built-in form's name.
(define (sub-ten [x : i64]) : i64
  (- x 10))

(define (main) : i64
  (match sub-ten
    [neg (+ 100 (neg 7))]))