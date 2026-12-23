;; Macro called by another macro's template: its i64 operand names a function of its module.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.own-i64 (own-i64-value)))