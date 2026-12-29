;; The swap runs in a loop of the index.
(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (let
              [i : i64 0]
              (while (< i 1)
                (let
                  [o b]
                  (set! b c)
                  (set! c o))
                (+= i 1))
              i)))]
      [y (&mut (array-ref (deref c) 1))]
      (set! (deref x) 7)
      (deref y))))