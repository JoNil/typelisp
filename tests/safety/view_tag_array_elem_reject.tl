;; #13417: an expected array element view tag rejects another parameter's view.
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

(define (f [g : (& x (H p))] [q : (& y (H p))]) : (Array (in x (Box (V p))) 2)
  (array g.b q.b))

(define (main) : i64
  0)