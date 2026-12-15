;; Nor can a lambda's parameter.
(define (always [a : bool] [b : bool]) : bool
  true)

(define (call [f : (-> (-> bool bool bool) i64)]) : i64
  (f always))

(define (main) : i64
  (call
    (lambda ([and : (-> bool bool bool)]) : i64
      (if (and false false)
        42
        1))))