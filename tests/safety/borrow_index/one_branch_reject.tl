;; One branch of the index swaps the box.
(define (pick [swap? : bool]) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (if swap?
              (let
                [o b]
                (set! b c)
                (set! c o)
                1)
              0)))]
      [y (&mut (array-ref (deref c) 1))]
      (set! (deref x) 7)
      (deref y))))

(define (main) : i64
  (pick true))