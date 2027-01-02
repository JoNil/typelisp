;; #13448: ambiguous elided return on a lambda containing `(when false (return a))`
;; must report E0210 at the lambda span rather than E0206 inside `when`.
(defstruct Own
  (s String)
  (n i64))

(define (ambig-lam [r : (& Own)]) : i64
  (let
    [f
      (lambda ([a : (& Own)] [_b : (& Own)]) : (& Own)
        (begin
          (when false (return a))
          a))]
    (f r r).n))

(define (main) : i64
  0)