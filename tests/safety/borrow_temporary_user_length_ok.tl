;; A user `length` is an ordinary callable: a borrowed temporary is checked
;; against its signature and resolves to the user's function.
(define (length [_values : (& (Array i64 0))]) : i64
  42)

(define (main) : i64
  (length (& (array))))