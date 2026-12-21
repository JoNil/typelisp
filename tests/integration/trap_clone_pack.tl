;; Recursive argument packing changes the function symbol. Both divisions
;; use the same dividend but have distinct source locations and divisors.
(import stdlib.io)
(import stdlib.string)

(define (scan
  [data : (& (Slice i64))]
  [start : i64]
  [count : i64]
  [bias : i64]
  [scale : i64]
  [den : i64]
  [depth : i64]) : i64
  (if (< depth 2)
    (let
      [value (+ bias (array-ref data start))]
      [scaled (shl (* value scale) count)]
      (if (= depth 0)
        (/ scaled den)
        (% scaled start)))
    (+
      (scan data start count bias scale den (- depth 1))
      (scan data start count bias scale den (- depth 2)))))

(define (main) : i64
  (let
    [start (string.>int (io.arg 1))]
    [count (string.>int (io.arg 2))]
    [den (string.>int (io.arg 3))]
    [data : (Array i64 4) (array 1 4 9 16)]
    (scan (& data) start count 3 3 den 3)))