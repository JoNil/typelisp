(defstruct S
  (x i64))

(define (main) : i64
  (let
    [t (tuple (box (S 1)) 0)]
    (set!
      (deref (tuple-ref t 0)).x
      (begin
        (set! t (tuple (box (S 2)) 1))
        9))
    (deref (tuple-ref t 0)).x))