(defmacro (skip [_v : i64]) : i64
  `(cast 1 : i64))

(defmacro (unwrap [v : Expr]) : Expr
  `(deref ,v))

(define (read-slot [p : (Ptr (Tuple (Box (Tuple i64 i64)) i64))]) : i64
  (skip (tuple-ref (unwrap (tuple-ref (unwrap p) 0)) 0)))

(define (main) : i64
  0)