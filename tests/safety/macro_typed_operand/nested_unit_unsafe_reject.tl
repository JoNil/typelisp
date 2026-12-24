;; Macro called by another macro's template: its `unsafe` does not cover its unit operand.
(import operand_macros_nested as ops)

(unsafe
  (define (raw-operand) : unit
    unit))

(define (main) : i64
  (ops.unsafe-unit (raw-operand)))