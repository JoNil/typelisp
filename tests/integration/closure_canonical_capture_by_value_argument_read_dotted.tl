;; #9097: a closure passed as an argument reads a field of its own by-value capture; the place is a dotted field place.
(defstruct Cell
  (value i64))

(define (take [f : (-> i64 i64)]) : i64
  (f 3))

(define (main) : i64
  (let
    [c (Cell 39)]
    (take
      (lambda ([n : i64]) : i64
        (+ n c.value)))))