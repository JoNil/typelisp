;; One error inside an operand: a `let` initialiser of another type.
(defmacro (keep-string [v : String]) : i64
  `(let
    [t : String ,v]
    1))

(define (main) : i64
  (keep-string
    (let
      [_n : i64 "one"]
      "s")))