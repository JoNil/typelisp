;; #13448: ambiguous elided return on a lambda with a macro `let` preserves
;; the exact signature diagnostic from normal typechecking.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b.n))

(define (ambig-lam [r : (& Own)]) : i64
  (let
    [f
      (lambda ([a : (& Own)] [_b : (& Own)]) : (& Own)
        (let
          [_q (peek (deref a))]
          a))]
    (f r r).n))

(define (main) : i64
  0)