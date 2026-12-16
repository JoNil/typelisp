;; The alias's module has no macro `T`, so `Tok.T` remains the imported variant.
(import e.*)
(import gp as Tok)

(define (main) : i64
  (val (Tok.T 5)))