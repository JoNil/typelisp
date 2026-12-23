;; Imported macro: it drops an operand that is no i64.
(import operand_macros as ops)

(define (main) : i64
  (ops.drop-i64 true))