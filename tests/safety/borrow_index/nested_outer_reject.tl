;; The outer of two indexes swaps the box; the inner one is a literal.
(define (main) : i64
  (let
    [b : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    [c : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    (let
      [x
        (&mut
          (array-ref
            (array-ref
              (deref b)
              (let
                [o b]
                (set! b c)
                (set! c o)
                1))
            0))]
      [y (&mut (array-ref (array-ref (deref c) 1) 0))]
      (set! (deref x) 7)
      (deref y))))