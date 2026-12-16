;; Nor the name of a macro a `.*` import brings in.
(import macro_name_import.macro_name_lib.*)

(define (constant [a : i64]) : i64
  42)

(define (main) : i64
  (let
    [add-one constant]
    (add-one 1)))