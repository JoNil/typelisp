;; In an untyped `let`, a computed operand has the parameter's type and a literal
;; the default one.
(defmacro (narrow [name : Expr] [n : i8]) : Decls
  `(define (,name) : i64
    (let
      [x ,n]
      (cast (/ (* x 60) 4) : i64))))

(defmacro (wide [name : Expr] [n : i64]) : Decls
  `(define (,name) : i64
    (let
      [x ,n]
      (cast (/ (* x 1000000) 1000000) : i64))))

(narrow narrow-literal 5)

(narrow narrow-computed (+ 2 3))

(narrow narrow-cast (cast 5 : i8))

(wide wide-computed (* 5 1000))

(wide wide-large (* 5000000 1000))

(define (main) : i64
  (if (and
    (= (narrow-literal) 75)
    (= (narrow-computed) 11)
    (= (narrow-cast) 11)
    (= (wide-computed) 5000)
    (= (wide-large) 5000000000))
    42
    13))