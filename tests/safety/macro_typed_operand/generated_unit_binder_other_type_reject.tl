;; Macro of a generated module: it moves `x`, no unit, under a new `x` that is one.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (ops.under-unit x unit x)))