(defmacro (unwrap [v : Expr]) : Expr
  `(deref ,v))

(define (main) : i64
  (let
    [b (box (tuple (box (tuple 40 2)) 1))]
    [f
      (lambda () : i64
        (set! (tuple-ref (unwrap (tuple-ref (unwrap b) 0)) 0) 42)
        (cast (tuple-ref (unwrap (tuple-ref (unwrap b) 0)) 0) : i64))]
    (f)))