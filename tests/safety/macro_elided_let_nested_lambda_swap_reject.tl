;; #13448: an inner lambda's elided lifetime is distinct from an enclosing
;; function's elided lifetime, even through a macro-generated `let`.
(defstruct Own
  (s String)
  (n i64))

(defmacro (id-ref [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b))

(define (bad [r : (& Own)]) : i64
  (let
    [f
      (lambda ([_x : (& Own)]) : (& Own)
        (let
          [q (id-ref (deref r))]
          q))]
    (f r).n))

(define (main) : i64
  0)