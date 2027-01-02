;; A macro passes its operand on, and another uses it twice.
(defmacro (twice [n : i64]) : Module
  `(begin
    (module demo.twice)
    (define (answer) : i64
      (+ ,n ,n))))

(defmacro (outer [n : i64]) : Module
  `(begin
    (module demo.outer)
    (import (twice ,n) as in)
    (define (answer) : i64
      (in.answer))))

(defmacro (inner-decl [n : i64] [s : String]) : Decls
  `(define (declared) : i64
    (+ ,n ,n)))

(defmacro (outer-decl [n : i64] [s : String]) : Decls
  `(inner-decl ,n ,s))

(import (outer (+ 10 1)) as a)
(import (twice (- 12 1)) as b)

(outer-decl (* 5 2) "x")

(outer-decl (+ 5 5) "x")

(define (main) : i64
  (if (and (= (a.answer) 22) (= (b.answer) 22) (= (declared) 20))
    42
    13))