;; #12657: assigning to a reference variable while (& r) returned through a call is live must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (id [m : (& a M)]) : (& a M)
  m)

(define (rm [m : (& M)]) : i64
  m.a)

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r
      (if c
        (& g.m)
        (& g.o))]
    [rr (id (& r))]
    (set! r (& g.o))
    (rm rr)))

(define (main) : i64
  (f true))