;; The user macro runs inside the expansion of `for`; it is still the user's.
(import stdlib.comptime)

(defmacro (build) : unit
  (comptime.expr-for-owned-step
    (comptime.expr-var "items")
    `0
    (comptime.expr-var "x")
    (comptime.expr-bool true)
    `unit))

(define (main) : i64
  (for [_item (array "a" "b")]
    (build))
  0)