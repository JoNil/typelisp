(defstruct Inner
  (tag i64)
  (bx (Box i64)))

(define (main) : i64
  (let
    [o : Inner (Inner 1 (box 1))]
    (with-arena va (set! o.bx (box 9)))
    (deref o.bx)))