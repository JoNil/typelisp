;; #13417: nested view tags inside tuple elements must match the declared view.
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

(define (f [g : (& x (H p))] [q : (& y (H p))] [c : i64]) : (Tuple
    (in x (Box (V p)))
    i64)
  (if (= c 1)
    (tuple g.b 1)
    (tuple q.b 1)))

(define (main) : i64
  0)