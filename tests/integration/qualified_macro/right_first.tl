(import right as r)
(import left as right)

(define (main) : i64
  (if (and
    (= (right.left-only) 1)
    (= (r.sibling-macro) 42)
    (= (r.sibling-function) 42))
    42
    1))