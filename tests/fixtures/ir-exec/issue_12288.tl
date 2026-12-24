(import stdlib.io)

;; bounds_group must not read a parameter again after it was overwritten through its address.
(define (probe [arr : (& (Array i64 8))] [x : i64]) : i64
  (let
    [a : i64 x]
    [b : i64 (+ a 1)]
    [_ : i64 (replace! x 0)]
    (+ (array-ref arr a) (array-ref arr b))))

(define (main) : i64
  (let
    [arr : (Array i64 8) (array 10 20 30 40 50 60 70 80)]
    [s : i64 (probe (& arr) (+ (io.arg-count) 8))]
    (io.println "not reached {}" (= s s))
    0))