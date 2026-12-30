;; #12657/#12655: assigning to a plainly initialized reference variable while (& r) is live must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (rm [m : (& M)]) : i64
  m.a)

(define (f) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r (& g.m)]
    [rr (& r)]
    (set! r (& g.o))
    (rm (deref rr))))

(define (main) : i64
  (f))