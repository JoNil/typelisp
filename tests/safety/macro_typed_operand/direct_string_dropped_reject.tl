;; Imported macro: it drops an operand that is no String.
(import operand_macros as ops)

(define (main) : i64
  (ops.drop-string 5))