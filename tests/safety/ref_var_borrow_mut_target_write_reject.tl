;; #12657: writing through a &mut reference variable while (& r) is live must still be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (rm [m : (& M)]) : i64
  m.a)

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r
      (if c
        (&mut g.m)
        (&mut g.o))]
    [rr (& r)]
    (set! r.a 99)
    (rm (deref rr))))

(define (main) : i64
  (f true))