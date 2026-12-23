;; Macro of a generated module: its `unsafe` does not cover its unit operand.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(unsafe
  (define (raw-operand) : unit
    unit))

(define (main) : i64
  (ops.unsafe-unit (raw-operand)))