;; Macro called by another macro's template: it moves `x`, no unit, under a new `x` that is one.
(import operand_macros_nested as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (ops.under-unit x unit x)))