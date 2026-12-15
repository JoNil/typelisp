(define (always [a : bool] [b : bool]) : bool
  true)

(defmacro (add-one [a : i64]) : i64
  `(+ ,a 1))

(defmacro (both [a : bool] [b : bool]) : bool
  `(and ,a ,b))

(defmacro (yes [a : bool] [b : bool]) : bool
  `(if ,a
    true
    true))

(defmacro (call-with-false [f : Expr]) : bool
  `(let
    [and : (-> bool bool bool) ,f]
    (and false false)))