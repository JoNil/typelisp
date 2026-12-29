;; A shared borrow holds its box too: `x` would see the write through `y`.
(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x
        (&
          (array-ref
            (deref b)
            (let
              [o b]
              (set! b c)
              (set! c o)
              1)))]
      [y (&mut (array-ref (deref c) 1))]
      (set! (deref y) 7)
      (deref x))))