;; The later binder wins even when the argument names the older one first.
(defstruct Point
  (x i64))

(defenum Item
  (Value Point))

(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [first : i64 1]
    (match (Value (Point 2))
      [(Value second)
        (let
          [other : i64 3]
          (+ other (g (+ first second.x))))])))