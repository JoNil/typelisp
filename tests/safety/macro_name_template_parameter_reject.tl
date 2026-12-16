;; A template's function-typed parameter is reported at the template.
(define (always [a : bool] [b : bool]) : bool
  true)

(define (call [comptime N : i64] [and : (-> bool bool bool)]) : i64
  (if (and false false)
    N
    1))

(define (main) : i64
  (call 42 always))