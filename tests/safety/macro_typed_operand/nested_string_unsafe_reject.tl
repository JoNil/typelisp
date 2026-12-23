;; Macro called by another macro's template: its `unsafe` does not cover its String operand.
(import operand_macros_nested as ops)

(unsafe
  (define (raw-operand) : String
    "five"))

(define (main) : i64
  (ops.unsafe-string (raw-operand)))