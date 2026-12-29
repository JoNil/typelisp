(defstruct S
  (x i64))

(define (go [r : (&mut (Box S))]) : i64
  (set!
    (deref (deref r)).x
    (begin
      (set! (deref r) (box (S 2)))
      9))
  (deref (deref r)).x)

(define (main) : i64
  (let
    [b (box (S 1))]
    (go (&mut b))))