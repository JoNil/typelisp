;; `(neg 7)` would be the operator, not `twice`.
(import reserved_form_name_lib.twice as neg)

(define (main) : i64
  (+ 100 (neg 7)))