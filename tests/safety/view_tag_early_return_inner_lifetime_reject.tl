;; #13417: early `return` cannot satisfy outer view tag `(in x ...)` using an
;; inner lifetime `y` inside `(in x (Box (V y)))`.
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

(define (f [g : (& x (H y))] [q : (& y (H y))] [c : i64]) : (in x (Box (V y)))
  (begin
    (when (!= c 1) (return q.b))
    g.b))

(define (main) : i64
  0)