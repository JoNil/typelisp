(define (f [b : (Box i64)]) : (Box i64)
  (box (+ (deref b) 40)))

(define (main) : i64
  (let
    [b : (Box i64) (box 2)]
    (set! b (f b))
    (deref b)))