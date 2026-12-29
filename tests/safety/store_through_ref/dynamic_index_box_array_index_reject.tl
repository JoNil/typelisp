(define (run-index [i : i64]) : i64
  (let
    [v : (Array (Box (Array i64 2)) 2)
      (array (box (array 1 2)) (box (array 3 4)))]
    (set!
      (array-ref
        (deref (array-ref v i))
        (begin
          (set! (array-ref v 0) (box (array 5 6)))
          0))
      9)
    (array-ref (deref (array-ref v 0)) 0)))

(define (main) : i64
  (run-index 0))