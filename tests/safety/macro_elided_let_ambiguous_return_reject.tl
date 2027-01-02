;; #13448: ambiguous elided return on a function with a macro `let` preserves
;; the exact signature diagnostic from normal typechecking.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b.n))

(define (ambig [a : (& Own)] [_b : (& Own)]) : (& Own)
  (let
    [_q (peek (deref a))]
    a))

(define (main) : i64
  0)