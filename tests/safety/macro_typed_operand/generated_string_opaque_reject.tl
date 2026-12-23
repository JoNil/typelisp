;; Macro of a generated module: its String operand uses a private field of its module's struct.
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [v : ops.Vault (ops.vault)]
    (ops.own-string v.name)))