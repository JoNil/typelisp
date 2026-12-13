;; The first arm names another module's `A`, so it never matches `other.E.A`.
(import macro_short)
(import other)

(define (main) : i64
  (macro_short.which (other.E.A 42)))