;; #9097: a returned closure reads a field of its own by-value capture; the place is a dotted field place.
(defstruct Cell
  (value i64))

(define (make [c : Cell]) : (-> i64 i64)
  (lambda ([n : i64]) : i64
    (+ n c.value)))

(define (main) : i64
  ((make (Cell 1)) 41))