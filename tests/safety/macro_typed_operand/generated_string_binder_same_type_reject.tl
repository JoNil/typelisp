;; Macro of a generated module: it moves `x`, no String, under a new `x` of the same type.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (ops.under-string x (cast 7 : i64) x)))