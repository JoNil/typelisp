;; Imported macro: its unit operand names a function of its module.
(import operand_macros as ops)

(define (main) : i64
  (ops.own-unit (own-unit-value)))