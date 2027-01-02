;; #13417: an early `return` inside a lambda cannot return another parameter's view.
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

(define (main) : i64
  (let
    [_f
      (lambda ([a : (& x (H p))] [q : (& y (H p))] [c : i64]) : (in
          x
          (Box (V p)))
        (begin
          (when (!= c 1) (return q.b))
          a.b))]
    0))