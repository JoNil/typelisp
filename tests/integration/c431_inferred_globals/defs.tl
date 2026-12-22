(defenum Choice
  (First i64)
  (Second i64)
  (Left)
  (Right))

(defstruct Point
  (x i64))

(define (count-down [n : i64]) : i64
  (if (= n 0)
    42
    (count-down (- n 1))))

;; Reads `late`, whose own type is inferred too, and an earlier function.
(define early
  late)
(define base
  (count-down 2))
(define point
  (Point 42))
(define late
  42)