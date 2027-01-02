;; #13448: two elided reference parameters remain distinct through macro `let`.
(defstruct Own
  (s String)
  (n i64))

(defmacro (id-ref [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b))

(define (bad [a : (& Own)] [b : (& Own)]) : i64
  (let
    [p (id-ref (deref a))]
    (set! p (id-ref (deref b)))
    p.n))

(define (main) : i64
  0)