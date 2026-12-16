;; `wide` runs under a lane mask.
(import other)
(import star.*)

(define (main) : i64
  (let
    [out : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach
      ([i : i64 0 8])
      (if (> i 1)
        (set! (array-ref out i) (wide i))
        (set! (array-ref out i) 0)))
    (+
      (*
        10
        (if (= (array-ref out 3) (wide 3))
          1
          0))
      (if (= (array-ref out 3) (other.wide 3))
        1
        0))))