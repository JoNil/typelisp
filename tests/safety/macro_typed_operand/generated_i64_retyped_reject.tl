;; Macro of a generated module: it gives its i64 operand another type, which the operand has.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.retype-i64 (cast 5 : i32)))