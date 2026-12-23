;; Imported macro: it uses an operand that is no String twice.
(import operand_macros as ops)

(define (main) : i64
  (ops.dup-string 5))