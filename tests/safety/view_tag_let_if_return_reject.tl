;; #13417: a local `let` binding of an `if` view join keeps both tags on return.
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

(define (f [g : (& x (H p))] [q : (& y (H p))] [c : i64]) : (in x (Box (V p)))
  (let
    [r
      (if (= c 1)
        g.b
        q.b)]
    r))

(define (main) : i64
  0)