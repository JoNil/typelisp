;; One error inside an operand: a String that an earlier operand moved.
(defmacro (keep-string [v : String]) : i64
  `(let
    [t : String ,v]
    1))

(define (main) : i64
  (let
    [s : String "s"]
    [n : i64 (keep-string s)]
    (+ n (keep-string s))))