(import star.*)
(import other)

(define (main) : i64
  (let
    [out : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (add i)))
    (if (= (other.add 3) 103)
      (array-ref out 3)
      0)))