(defmacro (unwrap [v : Expr]) : Expr
  `(deref ,v))

(define (main) : i64
  (let
    [inner (box (tuple (box 40) (box 2)))]
    [b (box (tuple inner 0))]
    [x (tuple-ref (unwrap (tuple-ref (unwrap b) 0)) 0)]
    [y (tuple-ref (unwrap (tuple-ref (unwrap b) 0)) 0)]
    (cast (+ (deref x) (deref y)) : i64)))