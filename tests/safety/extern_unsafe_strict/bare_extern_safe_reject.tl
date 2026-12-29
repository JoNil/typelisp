;; A bare extern with (:safe) is still rejected; it must be wrapped in unsafe.
(extern (f [x : i64]) : i64 (:safe))

(define (main) : i64
  0)