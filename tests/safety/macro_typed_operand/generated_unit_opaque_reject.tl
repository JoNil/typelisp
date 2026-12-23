;; Macro of a generated module: its unit operand uses a private field of its module's struct.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [v : ops.Vault (ops.vault)]
    (ops.own-unit (set! v.number 5))))