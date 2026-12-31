;; #13417: an early `return` inside a loop cannot return another parameter's view.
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
    [i : i64 0]
    (while (< i 1)
      (when (!= c 1) (return q.b))
      (set! i (+ i 1)))
    g.b))

(define (main) : i64
  0)