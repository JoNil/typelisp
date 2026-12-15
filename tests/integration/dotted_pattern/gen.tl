(defenum E
  (A i64)
  (B)
  (C))

(defenum K
  (P E)
  (Q i64))

(defmacro (is-b [value : Expr]) : Expr
  `(match ,value
    [(gen.K.P gen.E.B) 1]
    [_ 2]))

;; The template's own names are this module's variants wherever it expands.
(defmacro (is-c [value : Expr]) : Expr
  `(match ,value
    [(K.P E.C) 1]
    [_ 2]))

;; A name a template binds stays a binder.
(defmacro (payload [value : Expr]) : Expr
  `(match ,value
    [(gen.K.P e)
      (match e
        [(E.A n) n]
        [_ 0])]
    [(gen.K.Q n) n]))