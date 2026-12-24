;; Macro of a generated module: it gives its String operand another type, which the operand has.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.retype-string (cast 5 : i64)))