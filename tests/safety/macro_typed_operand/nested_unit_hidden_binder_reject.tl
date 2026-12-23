;; Macro called by another macro's template: it puts `x`, no unit, under an `x` of its own that is one.
(import operand_macros_nested as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (ops.hide-unit x)))