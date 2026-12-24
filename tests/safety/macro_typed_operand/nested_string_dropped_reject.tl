;; Macro called by another macro's template: it drops an operand that is no String.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.drop-string 5))