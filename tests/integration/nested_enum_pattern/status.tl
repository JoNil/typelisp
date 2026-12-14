(defenum Status
  (Ok)
  (Err i64))

(define (failed) : Status
  (Err 42))