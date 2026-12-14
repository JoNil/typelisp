(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(defstruct Holder
  (b Op.Boxed)
  (n i64))

(define (take) : i64
  (let
    [h (Holder Op.B 1)]
    (+ (Op.peek (& h.b)) h.n)))

(define (main) : i64
  (+ (take) (take)))