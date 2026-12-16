;; The template is the fault; the enum type of that name is not callable.
(defenum or
  (First)
  (Second))

(define (or [comptime N : bool] [b : bool]) : bool
  b)

(define (main) : i64
  1)