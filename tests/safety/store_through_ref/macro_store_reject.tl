(defstruct S
  (x i64))

(defmacro (store-x [b : Expr] [v : Expr]) : Expr
  `(set! (deref ,b).x ,v))

(define (main) : i64
  (let
    [b (box (S 1))]
    (store-x
      b
      (begin
        (set! b (box (S 2)))
        9))
    (deref b).x))