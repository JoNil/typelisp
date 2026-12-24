;; Macro called by another macro's template: it moves an operand that is no unit into a lambda.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.lambda-unit (cast 5 : i64)))