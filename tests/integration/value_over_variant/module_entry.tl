;; A module whose name is an enum's: `nest.Grade.C` and `Mark.D` are the modules'
;; values in an expression and the enums' variants in a pattern.
(import nest.*)
(import nest.Grade)
(import Mark)
(import module_user)

(defmacro (borrow-grade) : Expr
  `(& nest.Grade.C))

(define (grade-pattern [g : (& _ Grade)]) : i64
  (match g
    [(nest.Grade.C) 1]
    [(nest.Grade.T n) n]))

(define (called) : i64
  (let
    [g (nest.Grade.T 1)]
    (grade-score (& g))))

;; The number of the first wrong form, or 0.
(define (check) : i64
  (cond
    [(!= (grade-score (& nest.Grade.C)) 5) 1]
    [(!= (grade-score (borrow-grade)) 5) 2]
    [(!= (called) 21) 3]
    [(!= (grade-pattern (& C)) 1) 4]
    [(!= (grade-pattern (& nest.Grade.C)) 5) 5]
    [(!= (mark-score (& Mark.D)) 7) 6]
    [(!= (mark-score (& D)) 200) 7]
    [(!= (Mark.own) 7) 8]
    [else 0]))

(define (main) : i64
  (cond
    [(!= (check) 0) (check)]
    [(!= (module_user.check) 0) (+ (module_user.check) 10)]
    [else 42]))