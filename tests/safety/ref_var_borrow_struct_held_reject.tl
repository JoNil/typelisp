;; #12657: assigning to a reference variable while (& r) is stored in a struct must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(defstruct Wrap
  (:lifetimes a)
  (r (& a M)))

(define (rm [m : (& M)]) : i64
  m.a)

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r
      (if c
        (& g.m)
        (& g.o))]
    [w (Wrap (& r))]
    (set! r (& g.o))
    (rm w.r)))

(define (main) : i64
  (f true))