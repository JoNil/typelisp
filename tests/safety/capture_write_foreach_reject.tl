;; #12474: a lane-wise element store.
(define (main) : i64
  (let
    [a : (Array i64 4) (array 5 0 0 0)]
    [f
      (lambda () : i64
        (foreach ([i : i64 0 4]) (set! (array-ref a i) i))
        (array-ref a 0))]
    (f)))