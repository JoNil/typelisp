;; One error inside an operand: an `if` condition that is no bool.
(defmacro (keep-i64 [v : i64]) : i64
  `(let
    [t : i64 ,v]
    t))

(define (main) : i64
  (keep-i64
    (if 1
      2
      3)))