;; A let-bound function named `length` shadows the builtin inside comptime; the
;; runtime binding cannot be called at compile time (#12348).
(define (main) : i64
  (let
    [length
      (lambda ([_x : String]) : i64
        42)]
    (comptime (length "abcd"))))