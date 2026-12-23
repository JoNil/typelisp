;; The operand moves a String, and the expansion uses it twice.
(defmacro (twice [v : String]) : i64
  `(let
    [a : String ,v]
    [b : String ,v]
    1))

(define (main) : i64
  (let
    [s : String "s"]
    (twice s)))