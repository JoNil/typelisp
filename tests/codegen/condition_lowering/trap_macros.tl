;; Conditions whose operands trap here or in the caller's file.
;; The second operand is the caller's. The other two are this file's.
(defmacro (all-of-three
  [items : Expr]
  [first-value : Expr]
  [caller-operand : Expr]
  [last-value : Expr]) : Expr
  `(and
    (= (array-ref ,items (+ ,first-value 1)) 0)
    ,caller-operand
    (= (/ 60 ,last-value) 60)))

(defmacro (any-of-three
  [items : Expr]
  [first-value : Expr]
  [caller-operand : Expr]
  [last-value : Expr]) : Expr
  `(or
    (!= (/ 60 ,first-value) 60)
    ,caller-operand
    (!= (array-ref ,items (+ ,last-value 1)) 0)))