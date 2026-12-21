;; A user `length` declaration shadows the builtin inside comptime, also under
;; an inspector condition; comptime does not call user functions (#12348).
(define (length [_x : String]) : i64
  42)

(define (main) : i64
  (comptime
    (if (expr-string? (expr-string "x"))
      (length "abcd")
      0)))