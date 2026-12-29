;; The box is reached through a `&mut` parameter.
(define (go [b : (&mut (Box (Array i64 2)))] [c : (&mut (Box (Array i64 2)))]) : i64
  (let
    [x
      (&mut
        (array-ref
          (deref (deref b))
          (let
            [o (replace! (deref b) (box (array 0 0)))]
            (set! (deref b) (replace! (deref c) o))
            1)))]
    [y (&mut (array-ref (deref (deref c)) 1))]
    (set! (deref x) 7)
    (deref y)))

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (go (&mut b) (&mut c))))