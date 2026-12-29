(defstruct S
  (x i64))

(define (swap! [p : (&mut (Box S))]) : i64
  (set! (deref p) (box (S 2)))
  9)

(define (main) : i64
  (let
    [b (box (S 1))]
    (set! (deref b).x (swap! (&mut b)))
    (deref b).x))