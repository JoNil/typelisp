;; #9097: an argument closure that reads its by-value capture folds the comptime value in its body; the place is a macro-built field node.
(defmacro (read-field [receiver : Expr]) : Expr
  (comptime.expr-struct-get receiver "value"))

(defstruct Cell
  (value i64))

(define (apply [f : (-> i64 i64)]) : i64
  (f 2))

(define (main) : i64
  (let
    [c (Cell 40)]
    (+
      c.value
      (apply
        (lambda ([n : i64]) : i64
          (- (+ (read-field c) (comptime (+ 1 1))) (* 20 n)))))))