;; A bare extern function declaration is rejected; it must be wrapped in unsafe.
(extern (f [x : i64]) : i64)

(define (main) : i64
  0)