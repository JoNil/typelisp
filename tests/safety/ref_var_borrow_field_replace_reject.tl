;; #12657: replace! on a reference struct field while (& w.r) is live must be E0207.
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
    [w
      (Wrap
        (if c
          (& g.m)
          (& g.o)))]
    [rr (& w.r)]
    (let
      [_ (replace! w.r (& g.o))]
      (rm (deref rr)))))

(define (main) : i64
  (f true))