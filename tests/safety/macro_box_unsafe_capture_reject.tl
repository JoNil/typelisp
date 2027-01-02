(defmacro (unwrap [v : Expr]) : Expr
  `(deref ,v))

(defmacro (read [v : Expr]) : Expr
  `(unsafe
    (tuple-ref (unwrap (tuple-ref (unwrap ,v) 0)) 0)))

(defstruct Slots
  (slot (Box (Tuple (Box (Tuple i64 i64)) i64))))

(define (read-slot [p : (Ptr Slots)]) : i64
  (read (deref p).slot))

(define (main) : i64
  0)