;; Macro called by another macro's template: it puts `x`, no i64, under an `x` of its own that is one.
(import operand_macros_nested as ops)

(define (main) : i64
  (let
    [x : bool true]
    (ops.hide-i64 x)))