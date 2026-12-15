;; A parameter of function type cannot take a prelude macro's name.
(define (always [a : bool] [b : bool]) : bool
  true)

(define (call [and : (-> bool bool bool)]) : i64
  (if (and false false)
    42
    1))

(define (main) : i64
  (call always))