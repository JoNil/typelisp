(import semantic.index.macro_dep.*)

(defmacro (bar [x : i64]) : i64
  `(+ ,x 1))

(define (plain [x : bool]) : bool
  x)