(defstruct S
  (x i64))

(defstruct H
  (:lifetimes r)
  (p (&mut r S)))

(define (go [a : (&mut r S)] [b : (&mut r S)]) : i64
  (let
    [h (H a)]
    (set!
      (deref h.p).x
      (begin
        (set! h (H b))
        9))
    (deref h.p).x))

(define (main) : i64
  (let
    [a (S 1)]
    [b (S 2)]
    (go (&mut a) (&mut b))))