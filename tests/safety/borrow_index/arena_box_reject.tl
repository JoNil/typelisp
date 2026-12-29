;; The box lies in an arena.
(define (main) : i64
  (with-arena
    a
    (let
      [b : (in a (Box (Array i64 2))) (box (array 0 0))]
      [c : (in a (Box (Array i64 2))) (box (array 0 0))]
      (let
        [x
          (&mut
            (array-ref
              (deref b)
              (let
                [o b]
                (set! b c)
                (set! c o)
                1)))]
        [y (&mut (array-ref (deref c) 1))]
        (set! (deref x) 7)
        (deref y)))))