;; #13417: lambda `if` join cannot satisfy outer view tag `(in x ...)` using an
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

(define (main) : i64
  (let
    [_f
      (lambda ([a : (& x (H y))] [q : (& y (H y))] [c : i64]) : (in
          x
          (Box (V y)))
        (if (= c 1)
          a.b
          q.b))]
    0))