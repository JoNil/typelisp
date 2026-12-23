;; Macro called by another macro's template: it uses an operand that is no String twice.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.dup-string 5))