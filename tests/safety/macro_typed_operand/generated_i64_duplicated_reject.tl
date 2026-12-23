;; Macro of a generated module: it uses an operand that is no i64 twice.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (ops.dup-i64 true))