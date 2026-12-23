;; Macro of a generated module: it moves `x`, no i64, under a new `x` that is one.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [x : bool true]
    (ops.under-i64 x (cast 7 : i64) x)))