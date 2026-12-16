;; A global function value that the prelude macro `and` hides in this module.
(define (always [a : bool] [b : bool]) : bool
  true)

(define and : (-> bool bool bool)
  always)

(define (use) : i64
  (if (and false false)
    42
    1))