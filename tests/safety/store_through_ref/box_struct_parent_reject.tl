(defstruct S
  (x i64)
  (y i64))

(defstruct H
  (b (Box S))
  (n i64))

(define (main) : i64
  (let
    [h (H (box (S 1 2)) 0)]
    (set!
      (deref h.b).x
      (begin
        (set! h (H (box (S 5 6)) 1))
        9))
    (deref h.b).x))