;; A two-phase `&mut` argument.
(define (write [x : (&mut i64)] [y : (&mut i64)]) : i64
  (set! (deref x) 7)
  (deref y))

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (write
      (&mut
        (array-ref
          (deref b)
          (let
            [o b]
            (set! b c)
            (set! c o)
            1)))
      (&mut (array-ref (deref c) 1)))))