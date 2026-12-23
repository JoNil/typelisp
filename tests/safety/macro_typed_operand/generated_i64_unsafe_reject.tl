;; Macro of a generated module: its `unsafe` does not cover its i64 operand.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(unsafe
  (define (raw-operand) : i64
    5))

(define (main) : i64
  (ops.unsafe-i64 (raw-operand)))