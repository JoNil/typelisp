;; A top-level `length` shadows the builtin on an array receiver (#12380).
(define (length [_values : (Array i64 3)]) : i64
  42)

(define (main) : i64
  (let
    [values : (Array i64 3) (array 1 2 3)]
    (length values)))