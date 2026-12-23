;; Macro called by another macro's template: its String operand names a function of its module.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.own-string (own-string-value)))