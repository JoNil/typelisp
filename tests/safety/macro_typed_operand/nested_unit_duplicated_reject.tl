;; Macro called by another macro's template: it uses an operand that is no unit twice.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.dup-unit 5))