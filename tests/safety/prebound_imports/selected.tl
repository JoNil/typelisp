(import defs.xgetbv)

(define (answer) : i64
  (xgetbv 0))