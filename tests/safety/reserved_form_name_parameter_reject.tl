;; A parameter of function type is called by its name, so the name is reserved.
(define (sub-ten [x : i64]) : i64
  (- x 10))

(define (apply [neg : (-> i64 i64)]) : i64
  (neg 7))

(define (main) : i64
  (+ 100 (apply sub-ten)))