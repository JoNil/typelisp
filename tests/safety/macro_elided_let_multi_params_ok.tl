;; #13448: multiple elided reference parameters remain visible and usable
;; inside macro-generated `let` initializers.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek2 [x : Expr] [y : Expr]) : Expr
  `(let
    [bx (& ,x)]
    [by (& ,y)]
    (+ bx.n by.n)))

(define (sum2 [a : (& Own)] [b : (& Own)]) : i64
  (let
    [q (peek2 (deref a) (deref b))]
    q))

(define (main) : i64
  (let
    [x (Own "a" 19)]
    [y (Own "b" 23)]
    (sum2 (& x) (& y))))