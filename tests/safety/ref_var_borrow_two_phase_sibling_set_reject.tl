;; #12657: assigning to a &mut reference variable in a sibling call argument after (&mut r) must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M)
  (q M))

(define (take [m : (&mut M)] [x : i64]) : i64
  (+ m.a x))

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)) (M 3 (box 3)))]
    [r
      (if c
        (&mut g.m)
        (&mut g.o))]
    (take
      (&mut r)
      (begin
        (set! r (&mut g.q))
        1))))

(define (main) : i64
  (f true))