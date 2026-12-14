;; `wide` is called by a helper of an imported module's vector body.
(import other)
(import star.*)

(define (wrap [x : i64]) : i64
  (wide x))

(define (run) : i64
  (let
    [out : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (wrap i)))
    (+
      (*
        10
        (if (= (array-ref out 3) (wide 3))
          1
          0))
      (if (= (array-ref out 3) (other.wide 3))
        1
        0))))