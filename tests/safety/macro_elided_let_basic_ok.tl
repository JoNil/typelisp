;; #13448: macro-generated `let` over an elided parameter reference.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b.n))

(defmacro (peek-i32 [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    1))

(defmacro (id-ref [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b))

(define (g [r : (& Own)]) : i64
  (let
    [q (peek (deref r))]
    q))

(define (g32 [r : (& Own)]) : i32
  (let
    [q (peek-i32 (deref r))]
    q))

(define (pass [r : (& Own)]) : (& Own)
  (let
    [q (id-ref (deref r))]
    q))

(define (main) : i64
  (let
    [x (Own "ok" 40)]
    [p (pass (& x))]
    (+ (g p) (cast (g32 p) : i64))))