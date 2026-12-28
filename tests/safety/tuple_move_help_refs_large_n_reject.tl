(define (take [t : (Tuple (Array bool 300) (& r i64) (Box i64))]) : i64
  (deref (tuple-ref t 2)))

(define (use [x : (& r i64)]) : i64
  (let
    [t (tuple (make-array bool 300) x (box (cast 7 : i64)))]
    (+ (take t) (take t))))

(define (main) : i64
  (let
    [n : i64 1]
    (use (& n))))