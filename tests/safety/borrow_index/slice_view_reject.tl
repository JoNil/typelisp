;; A slice of the element the index selects.
(define (main) : i64
  (let
    [b : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    [c : (Box (Array (Array i64 2) 2)) (box (array (array 0 0) (array 0 0)))]
    (let
      [x
        (slice-mut-view
          (array-ref
            (deref b)
            (let
              [o b]
              (set! b c)
              (set! c o)
              1))
          0
          2)]
      [y (&mut (array-ref (array-ref (deref c) 1) 0))]
      (set! (array-ref x 0) 7)
      (deref y))))