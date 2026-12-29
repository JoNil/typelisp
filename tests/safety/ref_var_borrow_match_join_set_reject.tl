;; #12657: assigning to a match-joined reference variable while (& r) is live must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(defenum Pick
  (First)
  (Second))

(define (rm [m : (& M)]) : i64
  m.a)

(define (f [k : Pick]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r
      (match k
        [(Pick.First) (& g.m)]
        [(Pick.Second) (& g.o)])]
    [rr (& r)]
    (set! r (& g.o))
    (rm (deref rr))))

(define (main) : i64
  (f (Pick.First)))