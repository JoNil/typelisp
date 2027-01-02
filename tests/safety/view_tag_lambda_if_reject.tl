;; #13417: a lambda `if` join cannot drop another parameter's view tag.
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
        (if (= c 1)
          a.b
          q.b))]
    0))