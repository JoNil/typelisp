(defmacro (count [value : Expr]) : Expr
  `(let
    [s : i64 0]
    (for [a.b ,value]
      (+= s 1))
    s))

(define (main) : i64
  (let
    [xs : (Array i64 3) (array 1 2 3)]
    (count (& xs))))