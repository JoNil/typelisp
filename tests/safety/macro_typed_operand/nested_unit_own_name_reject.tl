;; Macro called by another macro's template: its unit operand names a function of its module.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.own-unit (own-unit-value)))