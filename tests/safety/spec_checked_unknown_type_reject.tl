;; An alias-only import does not bring the dependency's `Pair` into scope.
(import spec_checked_dep as d)

(define (main) : i64
  (d.g (size-of (type Pair))))