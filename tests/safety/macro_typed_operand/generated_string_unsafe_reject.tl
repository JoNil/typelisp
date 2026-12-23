;; Macro of a generated module: its `unsafe` does not cover its String operand.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(unsafe
  (define (raw-operand) : String
    "five"))

(define (main) : i64
  (ops.unsafe-string (raw-operand)))