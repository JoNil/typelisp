;; Macro called by another macro's template: it moves an operand that is no String into a lambda.
(import operand_macros_nested as ops)

(define (main) : i64
  (ops.lambda-string (cast 5 : i64)))