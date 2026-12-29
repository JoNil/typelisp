;; `replace!` would write the element `r` borrows from `c`.
(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [z : (Box (Array i64 2)) (box (array 0 0))]
      (let
        [r (& (array-ref (deref z) 1))]
        (let
          [old
            (replace!
              (array-ref
                (deref b)
                (let
                  [o b]
                  (set! b c)
                  (set! c o)
                  (set! r (& (array-ref (deref c) 1)))
                  1))
              7)]
          (+ old (deref r)))))))