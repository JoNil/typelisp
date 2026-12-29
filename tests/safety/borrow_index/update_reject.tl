;; `+=` borrows its element once, and would write the box that moved to `c`.
(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (+=
      (array-ref
        (deref b)
        (let
          [o b]
          (set! b c)
          (set! c o)
          1))
      7)
    (array-ref (deref c) 1)))