(import left as right)
(import right as left)

(define (main) : i64
  (if (and
    (= (right.answer) 1)
    (= (left.answer) 42)
    (= (left.sibling-macro) 42))
    42
    1))