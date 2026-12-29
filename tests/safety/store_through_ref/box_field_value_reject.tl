(defstruct S
  (x i64)
  (y i64))

(defstruct H
  (b (Box S))
  (c (Box S)))

(define (main) : i64
  (let
    [h (H (box (S 1 2)) (box (S 3 4)))]
    (set!
      (deref h.b).x
      (begin
        (set! h.b (box (S 5 6)))
        9))
    (deref h.b).x))