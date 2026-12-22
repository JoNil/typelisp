;; #12474: an element of a by-value captured array.
(define (main) : i64
  (let
    [a : (Array i64 4) (array 5 0 0 0)]
    [f
      (lambda () : i64
        (set! (array-ref a 0) (+ (array-ref a 0) 1))
        (array-ref a 0))]
    (f)))