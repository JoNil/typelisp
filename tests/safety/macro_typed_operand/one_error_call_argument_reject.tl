;; One error inside an operand: a call argument of another type.
(defmacro (keep-string [v : String]) : i64
  `(let
    [t : String ,v]
    1))

(define (name [_n : i64]) : String
  "n")

(define (main) : i64
  (keep-string (name true)))