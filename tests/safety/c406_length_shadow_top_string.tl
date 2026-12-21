;; A top-level `length` shadows the builtin on a string receiver (#12380).
(define (length [_text : String]) : i64
  42)

(define (main) : i64
  (length "abc"))