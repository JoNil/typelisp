;; Imported macro: it moves an operand that is no i64 into a lambda.
(import operand_macros as ops)

(define (main) : i64
  (ops.lambda-i64 (cast 5 : i32)))