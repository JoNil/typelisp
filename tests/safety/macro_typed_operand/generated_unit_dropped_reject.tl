;; Macro of a generated module: it drops an operand that is no unit.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.drop-unit 5))