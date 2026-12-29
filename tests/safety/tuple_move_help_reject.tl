(define (take [t : (Tuple (Array bool 4) (Box i64))]) : i64
  (deref (tuple-ref t 1)))

(define (main) : i64
  (let
    [t (tuple (array true false true false) (box (cast 7 : i64)))]
    (+ (take t) (take t))))