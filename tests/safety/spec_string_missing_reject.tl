;; Specialization checks the argument in the dependency that calls accept.
(import spec_string_missing_dep)

(define (main) : i64
  (spec_string_missing_dep.f))