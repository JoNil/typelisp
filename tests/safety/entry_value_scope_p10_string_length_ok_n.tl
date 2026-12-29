;; Helper for entry_value_scope_p10_string_length_ok (#9687).
(import stdlib.string)

(define (n-prel) : i64
  (string-length "abc"))