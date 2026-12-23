;; Imported macro: it drops an operand that is no unit.
(import operand_macros as ops)

(define (main) : i64
  (ops.drop-unit 5))