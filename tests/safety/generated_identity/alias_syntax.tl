(import alias_syntax_dep as p)

(defstruct Syntax
  (v i64))

(import (p.emit (+ 40 2)) as g)

(define (main) : i64
  (g.answer))