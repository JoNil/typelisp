;; #13417: an early `return` cannot return a view of a different parameter.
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
  (begin
    (when (!= c 1) (return q.b))
    g.b))

(define (main) : i64
  0)