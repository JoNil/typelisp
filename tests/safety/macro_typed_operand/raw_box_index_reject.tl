(defmacro (skip [_v : i64]) : i64
  `(cast 1 : i64))

(defstruct Slots
  (items (Array (Box (Tuple i64 i64)) 1)))

(define (read-slot [p : (Ptr Slots)]) : i64
  (unsafe
    (skip (tuple-ref (deref (array-ref (deref p).items (ann 0 : bool))) 0))))

(define (main) : i64
  0)