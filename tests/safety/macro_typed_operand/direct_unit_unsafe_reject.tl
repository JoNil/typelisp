;; Imported macro: its `unsafe` does not cover its unit operand.
(import operand_macros as ops)

(unsafe
  (define (raw-operand) : unit
    unit))

(define (main) : i64
  (ops.unsafe-unit (raw-operand)))