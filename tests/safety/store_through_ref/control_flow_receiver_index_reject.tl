(define (go [cond : bool]) : i64
  (let
    [b1 : (Box (Array i64 2)) (box (array 1 2))]
    [b2 : (Box (Array i64 2)) (box (array 3 4))]
    (set!
      (array-ref
        (if cond
          (deref b1)
          (deref b2))
        (begin
          (set! b1 (box (array 5 6)))
          0))
      9)
    (array-ref (deref b1) 0)))

(define (main) : i64
  (go true))