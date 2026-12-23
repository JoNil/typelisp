;; One error inside an operand: a field the struct lacks.
(defmacro (keep-i64 [v : i64]) : i64
  `(let
    [t : i64 ,v]
    t))

(defstruct Pair
  (left i64)
  (right i64))

(define (main) : i64
  (keep-i64 (Pair 1 2).middle))