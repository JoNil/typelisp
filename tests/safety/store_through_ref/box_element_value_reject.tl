(defstruct S
  (x i64))

(define (main) : i64
  (let
    [v : (Array (Box S) 2) (array (box (S 1)) (box (S 2)))]
    (set!
      (deref (array-ref v 0)).x
      (begin
        (set! (array-ref v 0) (box (S 3)))
        9))
    (deref (array-ref v 0)).x))