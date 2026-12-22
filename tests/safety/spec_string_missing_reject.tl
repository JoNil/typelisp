;; The caller in the dependency cannot use the entry module's import.
(import stdlib.string)
(import spec_string_missing_dep)

(define (main) : i64
  (+ (string.string-length "abc") (spec_string_missing_dep.f)))