(define (main) : i64
  (let
    [b : (Box (Box i64)) (box (box 1))]
    (with-arena va (set! (deref b) (box 9)))
    (deref (deref b))))