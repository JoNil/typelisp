;; Imported macro: it gives its String operand another type, which the operand has.
(import operand_macros as ops)

(define (main) : i64
  (ops.retype-string (cast 5 : i64)))