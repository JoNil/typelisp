(define (go [cond : bool]) : i64
  (let
    [b1 : (Box (Array i64 2)) (box (array 1 2))]
    [b2 : (Box (Array i64 2)) (box (array 3 4))]
    (set!
      (array-ref
        (if cond
          (deref b1)
          (deref b2))
        0)
      (begin
        (set! b2 (box (array 5 6)))
        9))
    (array-ref (deref b2) 0)))

(define (main) : i64
  (go true))