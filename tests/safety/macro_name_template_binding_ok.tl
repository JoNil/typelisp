;; A macro's own binding named `and` is what its template calls.
(import macro_name_import.macro_name_lib as lib)

(define (always [a : bool] [b : bool]) : bool
  true)

(define (main) : i64
  (if (lib.call-with-false always)
    42
    1))