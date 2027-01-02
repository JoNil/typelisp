;; #13448: ambiguous elided return on a function containing `(when false (return a))`
;; must report E0210 rather than E0206 inside `when`.
(defstruct Own
  (s String)
  (n i64))

(define (bad [a : (& Own)] [_b : (& Own)]) : (& Own)
  (begin
    (when false (return a))
    a))

(define (main) : i64
  0)