(defstruct S
  (a i64)
  (b i64))

(defenum E
  (A i64)
  (B)
  (C))

(defenum K
  (P E)
  (Q S))

(defmacro (m-struct [v : Expr]) : Expr
  `(match ,v
    [(gen/S a b) (- a b)]))

(defmacro (m-variant [v : Expr]) : Expr
  `(match ,v
    [(gen/K.P gen/E.B) 1]
    [_ 2]))

(defmacro (m-binding [v : Expr]) : Expr
  `(match ,v
    [(gen/K.P gen/B) 1]
    [_ 2]))