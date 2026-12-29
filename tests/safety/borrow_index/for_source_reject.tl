;; The borrowed source of a `for`.
(define (main) : i64
  (let
    [b : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    [c : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    (let
      [sum : i64 0]
      (for [x
        (&mut
          (array-ref
            (deref b)
            (let
              [o b]
              (set! b c)
              (set! c o)
              1)))]
        (set! (array-ref (array-ref (deref c) 1) 0) 7)
        (+= sum (deref x)))
      sum)))