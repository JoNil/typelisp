;; `(or false false)` would be the prelude macro, not `always`.
(import macro_name_lib.always as or)

(define (main) : i64
  (if (or false false)
    42
    1))