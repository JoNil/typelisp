(import stdlib.comptime)

(defmacro (bind [value : i64]) : i64
  (comptime.expr-match
    value
    (comptime.match-arm-list-cons
      (comptime.match-arm
        (comptime.pattern-binding-typed "a/b" `i64)
        (comptime.expr-int 1))
      (comptime.match-arm-list-empty))))

(define (main) : i64
  (bind 2))