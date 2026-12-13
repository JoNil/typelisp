;; The binding's function type is inferred, and the name is still reserved.
(define (sub-ten [x : i64]) : i64
  (- x 10))

(define (main) : i64
  (let
    [neg sub-ten]
    (+ 100 (neg 7))))