(defstruct S
  (x i64))

(define (main) : i64
  (let
    [b (box (S 1))]
    [c (box (S 2))]
    [ba : (Box (Array i64 2)) (box (array 1 2))]
    [ca : (Box (Array i64 2)) (box (array 3 4))]
    (let
      [v : i64
        (begin
          (set! b c)
          20)]
      (set! (deref b).x v))
    (let
      [i : i64
        (begin
          (set! ba ca)
          1)]
      (set! (array-ref (deref ba) i) 22))
    (+ (deref b).x (array-ref (deref ba) 1))))