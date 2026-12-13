(import left as right)
(import right as r)

(define (main) : i64
  (if (and (= (right.answer) 1) (= (r.answer) 42))
    42
    1))