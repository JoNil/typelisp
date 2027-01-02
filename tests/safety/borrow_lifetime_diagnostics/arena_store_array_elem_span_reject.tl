(define (main) : i64
  (let
    [arr : (Array (Box i64) 1) (array (box 1))]
    (with-arena va (set! (array-ref arr 0) (box 9)))
    (deref (array-ref arr 0))))