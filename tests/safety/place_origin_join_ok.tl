;; #12909 valid neighbours: joined views read through `&mut` stay readable beside
;; each other and beside a mutable borrow of a place no arm borrows, and end
;; their loans at their last use.
(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct K
  (v V)
  (b (Box V))
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct G
  (e E)
  (k K)
  (n i64))

(defstruct H
  (:lifetimes a)
  (r (& a V))
  (b (Box i64)))

(defstruct HG
  (:lifetimes a)
  (h (H a)))

(defstruct HM
  (:lifetimes a)
  (r (&mut a V))
  (b (Box i64)))

(defstruct HMG
  (:lifetimes a)
  (h (HM a)))

(defenum M
  (:lifetimes a)
  (P (H a))
  (Q))

(defstruct MG
  (:lifetimes a)
  (m (M a)))

(define (mv [n : i64]) : V
  (V.A (S (box n) 1)))

(define (mk [n : i64]) : G
  (G (E.Y (K (mv n) (box (V.B 1 1)) 1)) (K (mv (+ n 1)) (box (V.B 1 1)) 1) 1))

(define (val [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (two [v : (& x V)] [w : (&mut y V)]) : i64
  (begin
    (set! (deref w) (V.B 100 1))
    (val v)))

(define (view-join-if [c0 : bool] [c1 : bool]) : i64
  (let
    [g1 (mk 1)]
    [g2 (mk 3)]
    [g3 (mk 5)]
    [g4 (mk 7)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [k r.k]
    [k2 r3.k]
    [z
      (if c1
        k
        k2)]
    [a (two (& z.v) (&mut g4.k.v))]
    [b (+ (val (& z.v)) (val (& k.v)))]
    [d (two (& g2.k.v) (&mut g1.k.v))]
    (+ (+ a b) (+ d (val (& g1.k.v))))))

(define (view-join-cond [c0 : bool] [n : i64]) : i64
  (let
    [g1 (mk 1)]
    [g2 (mk 3)]
    [g3 (mk 5)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [k r.k]
    [k2 r3.k]
    [z (cond [(= n 0) k2] [else k])]
    [a (+ (val (& z.v)) (val (& k2.v)))]
    [d (two (& g2.k.v) (&mut g3.k.v))]
    (+ a (+ d (val (& g3.k.v))))))

(define (view-join-match [c0 : bool] [n : i64]) : i64
  (let
    [g1 (mk 1)]
    [g2 (mk 3)]
    [g3 (mk 5)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [m r.e]
    [m2 r3.e]
    [a
      (match (match n
        [0 m2]
        [_ m])
        [(Y b) (val (& b.v))]
        [(N) 0])]
    [d (two (& g2.k.v) (&mut g1.k.v))]
    (+ a (+ d (val (& g1.k.v))))))

(define (inner-ref-if [c : bool]) : i64
  (let
    [v1 (mv 1)]
    [v2 (mv 2)]
    [v3 (mv 3)]
    [hg1 (HG (H (& v1) (box 10)))]
    [hg2 (HG (H (& v2) (box 20)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z
      (if c
        h1
        h2)]
    [a (two z.r (&mut v3))]
    [b (+ (deref z.b) (val h1.r))]
    [d (two (& v2) (&mut v1))]
    (+ (+ a b) (+ d (val (& v1))))))

(define (inner-ref-cond [n : i64]) : i64
  (let
    [v1 (mv 1)]
    [v2 (mv 2)]
    [hg1 (HMG (HM (&mut v1) (box 10)))]
    [hg2 (HMG (HM (&mut v2) (box 20)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z (cond [(= n 0) h1] [else h2])]
    [a (+ (val (& (deref z.r))) (deref z.b))]
    [d (two (& v2) (&mut v1))]
    (+ a (+ d (val (& v1))))))

(define (inner-ref-match [n : i64]) : i64
  (let
    [v1 (mv 1)]
    [v2 (mv 2)]
    [v3 (mv 3)]
    [g1 (MG (M.P (H (& v1) (box 10))))]
    [g2 (MG (M.P (H (& v2) (box 20))))]
    [rg1 (&mut g1)]
    [rg2 (&mut g2)]
    [m1 rg1.m]
    [m2 rg2.m]
    [a
      (match (match n
        [0 m1]
        [_ m2])
        [(P h) (+ (deref h.b) (two h.r (&mut v3)))]
        [(Q) 0])]
    [d (two (& v2) (&mut v1))]
    (+ a (+ d (val (& v1))))))

(define (main) : i64
  (if (and
    (= (view-join-if true false) 118)
    (= (view-join-if false true) 116)
    (= (view-join-cond true 0) 116)
    (= (view-join-cond false 1) 114)
    (= (view-join-match true 0) 109)
    (= (view-join-match false 1) 107)
    (= (inner-ref-if true) 114)
    (= (inner-ref-if false) 125)
    (= (inner-ref-cond 0) 113)
    (= (inner-ref-cond 1) 124)
    (= (inner-ref-match 0) 113)
    (= (inner-ref-match 1) 124))
    42
    1))