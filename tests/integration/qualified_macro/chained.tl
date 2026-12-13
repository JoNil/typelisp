(import left as right)
(import right as third)
(import third as left)

(define (main) : i64
  (if (and (= (right.answer) 1) (= (third.answer) 42) (= (left.answer) 3))
    42
    1))