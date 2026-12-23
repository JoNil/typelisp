;; Imported macro: it uses an operand that is no unit twice.
(import operand_macros as ops)

(define (main) : i64
  (ops.dup-unit 5))