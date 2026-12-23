;; Macro called by another macro's template: it gives its unit operand another type, which the operand has.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.retype-unit (cast 5 : i64)))