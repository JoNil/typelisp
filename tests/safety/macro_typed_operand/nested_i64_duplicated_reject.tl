;; Macro called by another macro's template: it uses an operand that is no i64 twice.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.dup-i64 true))