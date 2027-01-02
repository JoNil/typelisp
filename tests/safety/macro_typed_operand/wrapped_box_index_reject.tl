(defmacro (skip [_v : i64]) : i64
  `(cast 1 : i64))

(defmacro (unwrap [v : Expr]) : Expr
  `(deref ,v))

(defstruct Slots
  (items (Array (Box (Tuple (Box (Tuple i64 i64)) i64)) 1)))

(define (read-slot [p : (Ptr Slots)]) : i64
  (unsafe
    (skip
      (tuple-ref
        (unwrap
          (tuple-ref (unwrap (array-ref (deref p).items (ann 0 : bool))) 0))
        0))))

(define (main) : i64
  0)