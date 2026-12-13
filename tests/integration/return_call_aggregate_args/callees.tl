;; Callees in another module for return_call_aggregate_args/shapes.tl.
(defstruct Words
  (a i64)
  (b i64)
  (c i64))

(define (two [k : i64] [v : (Array i64 2)])
  (:cold) : Words
  (Words (+ k (array-ref v 0)) (array-ref v 1) 3))

(define (bytes [v : (Array i8 4)] [k : i64])
  (:cold) : Words
  (Words (cast (array-ref v 0) : i64) (cast (array-ref v 3) : i64) k))