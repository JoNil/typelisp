(define (main) : i64
  (let
    [t : (Tuple i64 (Box i64)) (tuple 1 (box 1))]
    (with-arena va (set! (tuple-ref t 1) (box 9)))
    (deref (tuple-ref t 1))))