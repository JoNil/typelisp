;; #13417: a type annotation cannot retag a view with another parameter's lifetime.
(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (:lifetimes p)
  (A S)
  (B i64 i64)
  (C (& p i64)))

(defstruct H
  (:lifetimes p)
  (b (Box (V p)))
  (n i64))

(define (f [_g : (& x (H p))] [q : (& y (H p))]) : i64
  (let
    [_r (ann q.b : (in x (Box (V p))))]
    0))

(define (main) : i64
  0)