;; The loop is over: `break` after its body has no target.
(define (main) : i64
  (begin
    (while true
      (break))
    (break)
    0))