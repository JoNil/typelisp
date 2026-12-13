;; Closure calls compiled in another module than their targets.
(defstruct Wide
  (a i64)
  (b f64)
  (c i64)
  (d i64)
  (e i64))

(define (digits [f : (-> Wide (Array i64 5) f64 i64)])
  (:cold) : i64
  (+ 1 (f (Wide 1 2.0 3 4 5) (array 6 7 8 9 1) 2.0)))

(define (relay [f : (-> Wide (Array i64 5) f64 i64)] [times : i64])
  (:cold) : i64
  (if (= times 0)
    (digits f)
    (relay f (- times 1))))