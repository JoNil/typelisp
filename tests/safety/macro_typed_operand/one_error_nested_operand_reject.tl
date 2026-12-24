;; One error inside an operand: the operand of another macro call.
(defmacro (keep-i64 [v : i64]) : i64
  `(let
    [t : i64 ,v]
    t))

(defmacro (keep-string [v : String]) : i64
  `(let
    [t : String ,v]
    1))

(define (main) : i64
  (keep-i64 (+ 1 (keep-string 5))))