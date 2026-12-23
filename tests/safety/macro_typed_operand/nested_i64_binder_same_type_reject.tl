;; Macro called by another macro's template: it moves `x`, no i64, under a new `x` of the same type.
(import operand_macros_nested as ops)

(define (main) : i64
  (let
    [x : bool true]
    (ops.under-i64 x false x)))