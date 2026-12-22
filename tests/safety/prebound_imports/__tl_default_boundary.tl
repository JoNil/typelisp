;; A source module can have the same spelling as the default environment
;; boundary. Its exports are private to modules that import them.
(define (cpuid [_flag : bool]) : i64
  1)

(define (xgetbv [_flag : bool]) : i64
  2)