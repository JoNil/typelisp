(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HM
  (:lifetimes a)
  (r (&mut a V))
  (b (Box i64)))

(defenum MM
  (:lifetimes a)
  (PM (HM a))
  (QM))

(defstruct MMG
  (:lifetimes a)
  (m (MM a))
  (m2 (MM a)))

(define (two [v : (& x V)] [w : (&mut y V)]) : i64
  (match v
    [(A s)
      (let
        [q (& s.n)]
        (set! (deref w) (V.B 1234567 1))
        (deref (deref q)))]
    [(B q _) q]))

(define (q [g : (&mut x (MMG y))] [c : bool]) : i64
  (let
    [k g.m]
    [k2 g.m2]
    (match k
      [(PM h3)
        (match (cond [c k2] [else k])
          [(PM h) (two (& (deref h.r)) (&mut (deref h3.r)))]
          [(QM) 1])]
      [(QM) 0])))

(define (main) : i64
  0)