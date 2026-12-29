(defstruct N
  (n i64))

(define (bump [_c : (&mut r N)]) : unit
  (let
    [c _c]
    (set! c.n (+ (replace! c.n 0) 1))))

(define (partly-moved-box) : i64
  (let
    [b : (Box (Tuple (Box i64) (Box i64))) (box (tuple (box 1) (box 2)))]
    (match b
      [(box (tuple c _))
        (begin
          (set! (tuple-ref (deref b) 1) (box 5))
          (+ (deref c) (deref (tuple-ref (deref b) 1))))])))

(define (main) : i64
  (let
    [x (N 35)]
    (bump (&mut x))
    (+ x.n (partly-moved-box))))