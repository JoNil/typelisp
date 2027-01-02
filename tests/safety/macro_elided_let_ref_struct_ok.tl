;; #13448: ref-bearing struct built and returned inside a macro `let`
;; with an elided parameter lifetime.
(defstruct Own
  (s String)
  (n i64))

(defstruct Holder
  (:lifetimes a)
  (r (& a Own)))

(defmacro (wrap-own [e : Expr]) : Expr
  `(let
    [h (Holder (& ,e))]
    h))

(define (read-wrapped [r : (& Own)]) : i64
  (let
    [h (wrap-own (deref r))]
    h.r.n))

(define (main) : i64
  (let
    [x (Own "holder" 42)]
    (read-wrapped (& x))))