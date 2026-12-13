;; `(neg 7)` would be the operator, not `sub-ten`.
(import reserved_form_name_lib.sub-ten as neg)

(define (main) : i64
  (+ 100 (neg 7)))