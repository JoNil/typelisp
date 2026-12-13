;; A pattern that binds a function cannot take a built-in form's name.
(defstruct Ops
  (go (-> i64 i64)))

(define (sub-ten [x : i64]) : i64
  (- x 10))

(define (main) : i64
  (match (Ops sub-ten)
    [(Ops neg) (+ 100 (neg 7))]))