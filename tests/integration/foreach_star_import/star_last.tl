;; A bare name means the `.*` import, also in a vector body (#11721).
(import other)
(import star.*)

(define (main) : i64
  (let
    [out : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (add i)))
    (if (= (other.add 3) 103)
      (array-ref out 3)
      0)))