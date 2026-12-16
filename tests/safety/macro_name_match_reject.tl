;; A pattern binding of function type cannot take a prelude macro's name.
(defenum Holder
  (Hold (-> bool bool bool)))

(define (always [a : bool] [b : bool]) : bool
  true)

(define (main) : i64
  (match (Hold always)
    [(Hold and)
      (if (and false false)
        42
        1)]))