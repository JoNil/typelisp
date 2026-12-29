(defstruct Q
  (v i64))

(define (f) : i64
  3)

(define x
  (f))
(define y : i64
  (+ 1 2))
(define q
  (Q 5))
(define r
  (& q))