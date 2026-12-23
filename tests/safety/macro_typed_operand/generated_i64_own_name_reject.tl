;; Macro of a generated module: its i64 operand names a function of its module.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.own-i64 (own-i64-value)))