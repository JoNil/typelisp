;; #13448: nested elided lambdas each get distinct lambda-own lifetimes during
;; macro expansion, both with explicit and inferred return types.
(defstruct Own
  (s String)
  (n i64))

(defmacro (peek [e : Expr]) : Expr
  `(let
    [b (& ,e)]
    b.n))

(define (apply-own [f : (-> (& Own) i64)] [r : (& Own)]) : i64
  (f r))

(define (nested [r : (& Own)]) : i64
  (let
    [f
      (lambda ([x : (& Own)]) : i64
        (let
          [g
            (lambda ([y : (& Own)]) : i64
              (let
                [a (peek (deref r))]
                [b (peek (deref x))]
                [c (peek (deref y))]
                (+ a (+ b c))))]
          (g x)))]
    [h
      (apply-own
        (lambda ([z : (& Own)])
          (let
            [d (peek (deref z))]
            d))
        r)]
    (+ (f r) h)))

(define (main) : i64
  (let
    [x (Own "nest" 11)]
    (nested (& x))))