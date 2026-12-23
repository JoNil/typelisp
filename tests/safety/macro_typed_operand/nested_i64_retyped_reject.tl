;; Macro called by another macro's template: it gives its i64 operand another type, which the operand has.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.retype-i64 (cast 5 : i32)))