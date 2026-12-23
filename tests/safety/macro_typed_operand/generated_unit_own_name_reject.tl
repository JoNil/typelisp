;; Macro of a generated module: its unit operand names a function of its module.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.own-unit (own-unit-value)))