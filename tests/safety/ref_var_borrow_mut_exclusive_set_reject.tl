;; #12657: assigning to a &mut reference variable while (&mut r) is live must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M)
  (q M))

(define (rm [m : (&mut M)]) : i64
  m.a)

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)) (M 3 (box 3)))]
    [r
      (if c
        (&mut g.m)
        (&mut g.o))]
    [rr (&mut r)]
    (set! r (&mut g.q))
    (rm rr)))

(define (main) : i64
  (f true))