;; Dependency of the spec_checked_* cases.
(defstruct Pair
  (x i64)
  (y i64))

(define (g [comptime n : i64]) : i64
  n)

(define (count [comptime T : type]) : i64
  (g (struct-field-count (type T))))