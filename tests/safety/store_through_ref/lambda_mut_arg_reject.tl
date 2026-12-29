(defstruct S
  (x i64))

(define (main) : i64
  (let
    [b (box (S 1))]
    [f
      (lambda ([p : (&mut (Box S))]) : i64
        (set! (deref p) (box (S 2)))
        9)]
    (set! (deref b).x (f (&mut b)))
    (deref b).x))