(import macro_name_lib.*)

(define (two-more [a : i64]) : i64
  (add-one (add-one a)))