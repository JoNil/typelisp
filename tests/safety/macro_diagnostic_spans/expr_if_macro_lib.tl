(import stdlib.comptime)

;; Filler lines so line 10 is unrelated.
(defstruct Unrelated
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (unrelated-line-10 i64))

(defmacro (my-if [c : Expr] [t : Expr] [e : Expr]) : i64
  (comptime.expr-if c t e))

(defmacro (my-if-fold [c : Expr] [t : Expr] [e : Expr]) : i64
  (comptime.expr-list-fold-if
    (comptime.expr-list-cons c (comptime.expr-list-empty))
    t
    e
    false))

(defmacro (my-not [x : Expr]) : bool
  (comptime.expr-not x))