;; Macro called by another macro's template: its unit operand uses a private field of its module's struct.
(import operand_macros_nested as ops)
(import operand_macros)

(define (main) : i64
  (let
    [v : operand_macros.Vault (operand_macros.vault)]
    (ops.own-unit (set! v.number 5))))