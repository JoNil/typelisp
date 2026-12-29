(defstruct S
  (x i64))

(define (swap-box! [r : (&mut (Box S))]) : i64
  (set! (deref r) (box (S 3)))
  9)

(define (run [i : i64]) : i64
  (let
    [v : (Array (Box S) 2) (array (box (S 1)) (box (S 2)))]
    [r (&mut (array-ref v 0))]
    (set! (deref (array-ref v i)).x (swap-box! r))
    (deref (array-ref v 0)).x))

(define (main) : i64
  (run 0))