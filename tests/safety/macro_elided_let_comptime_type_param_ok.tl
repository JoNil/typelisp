;; #13448: comptime type parameter with elided reference parameter in macro `let`.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek-tag [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    (ann 7 : i64)))

(defmacro (id-ref [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b))

(define (peek-any [comptime T : type] [r : (& T)]) : i64
  (let
    [q (peek-tag (deref r))]
    q))

(define (id-any [comptime T : type] [r : (& T)]) : (& T)
  (let
    [q (id-ref (deref r))]
    q))

(define (main) : i64
  (let
    [x (Own "gen" 35)]
    [p (id-any (type Own) (& x))]
    (+ (peek-any (type Own) p) p.n)))