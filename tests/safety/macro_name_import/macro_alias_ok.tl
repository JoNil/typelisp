;; An imported macro may replace a prelude macro.
(import macro_name_lib.yes as and)

(define (main) : i64
  (if (and false false)
    42
    1))