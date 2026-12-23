;; Imported macro: it puts `x`, no String, under an `x` of its own that is one.
(import operand_macros as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (ops.hide-string x)))