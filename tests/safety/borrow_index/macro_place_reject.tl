;; The place and its index come from a macro.
(defmacro (element [box : Expr] [index : Expr]) : Expr
  `(&mut (array-ref (deref ,box) ,index)))

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x
        (element
          b
          (let
            [o b]
            (set! b c)
            (set! c o)
            1))]
      [y (&mut (array-ref (deref c) 1))]
      (set! (deref x) 7)
      (deref y))))