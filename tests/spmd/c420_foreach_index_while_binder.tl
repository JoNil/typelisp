;; A helper let binder mutated in a while loop must not capture the caller
;; foreach index of the same name (#11707). Exit 51.
(define (bump [x : i64]) : i64
  (let
    [t : i64 0]
    [k : i64 0]
    (while (< k 3)
      (set! t (+ t x))
      (set! k (+ k 1)))
    t))

(define (fill [out : (&mut (Slice i64))]) : unit
  (foreach ([t : i64 0 8]) (set! (array-ref out t) (bump t))))

(define (main) : i64
  (let
    [out (make-array i64 8)]
    (fill (&mut out))
    (+ (* 10 (array-ref out 1)) (array-ref out 7))))