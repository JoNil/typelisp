(defstruct S
  (x i64)
  (y i64))

(defenum Res
  (Ok i64)
  (Err i64))

(define (id [v : i64]) : i64
  v)

(define (rd [p : (& S)]) : i64
  (+ (deref p).y 2))

(define (behind-ref [p : (&mut S)]) : i64
  (set!
    (deref p).x
    (begin
      (set! (deref p).y 3)
      (rd p)))
  (+ (deref p).x (deref p).y))

(define (in-call [b : (&mut (Box S))]) : Res
  (set! (deref (deref b)).x (id 5))
  (Res.Ok (deref (deref b)).x))

(define (main) : i64
  (let
    [a : (Array i64 2) (array 1 2)]
    [ba : (Box (Array i64 2)) (box (array 1 2))]
    [i : i64 0]
    [s (S 1 2)]
    [b1 (box (S 1 4))]
    [b2 (box (S 2 0))]
    [b3 (box (S 6 0))]
    [bs (box (S 1 7))]
    (set!
      (array-ref
        a
        (begin
          (set! i 1)
          0))
      3)
    (set!
      (array-ref (deref ba) i)
      (begin
        (set! i 0)
        4))
    (set!
      (deref b1).x
      (begin
        (set! (deref b1).y 5)
        (set! b2 b3)
        (let
          [r (& (deref b1).y)]
          (deref r))))
    (let
      [rs (&mut (deref bs).y)]
      (set! (deref bs).x (id 5))
      (let
        [c
          (match (in-call (&mut b2))
            [(Res.Ok v) v]
            [(Res.Err e) e])]
        (+
          (array-ref a 0)
          (+
            (array-ref (deref ba) 1)
            (+
              (behind-ref (&mut s))
              (+
                (deref b1).x
                (+ (deref b1).y (+ c (+ (deref rs) (deref bs).x)))))))))))