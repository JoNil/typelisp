;; A generated module's global function value named like the prelude `and`.
(defmacro (maker [T : type]) : Module
  `(begin
    (module generated.macro_name_global)
    (define (always [a : bool] [b : bool]) : bool
      true)
    (define and
      always)
    (define (use) : i64
      (if (and false false)
        42
        1))))

(import (maker i64) as made)

(define (main) : i64
  (made.use))