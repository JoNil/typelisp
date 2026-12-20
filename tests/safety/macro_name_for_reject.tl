(define (always) : bool
  true)

(define (main) : i64
  (for [and (array always always)]
    (when (and true false) (return 1)))
  0)