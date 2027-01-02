(define (main) : i64
  (let
    [o : (Box i64) (box 1)]
    (with-arena va (replace! o (box 9)))
    (deref o)))