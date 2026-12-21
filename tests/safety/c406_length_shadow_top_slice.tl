;; A top-level `length` shadows the builtin on a slice receiver (#12380).
(define (length [_values : (& (Slice i64))]) : i64
  42)

(define (main) : i64
  (let
    [values : (Array i64 3) (array 1 2 3)]
    (length (slice-view values 0 2))))