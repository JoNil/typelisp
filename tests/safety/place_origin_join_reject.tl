;; #12909: a join (`if`, `cond`, `match`) of views read through `&mut` keeps every
;; loan its arms hold: each origin of a joined `&mut`, and the references inside
;; a viewed non-Copy struct or enum. Mutating a place one of them borrows while
;; the joined view is live is rejected (E0207). Each function but `mk`, `mv`,
;; `two` and `main` has one error.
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

(define (mk) : G
  (G
    (E.Y (K (V.A (S (box 7) 1)) (box (V.B 1 1)) 1))
    (K (V.A (S (box 7) 1)) (box (V.B 1 1)) 1)
    1))

(define (mv) : V
  (V.A (S (box 7) 1)))

(define (two [v : (& x V)] [w : (&mut y V)]) : i64
  (match v
    [(A s)
      (let
        [q (& s.n)]
        (begin
          (set! (deref w) (V.B 1234567 1))
          (deref (deref q))))]
    [(B q _) q]))

(define (mjoin-if [c0 : bool] [c1 : bool]) : i64
  (let
    [g1 (mk)]
    [g2 (mk)]
    [g3 (mk)]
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
    (two (& z.v) (&mut g1.k.v))))

(define (mjoin-cond [c0 : bool] [n : i64]) : i64
  (let
    [g1 (mk)]
    [g2 (mk)]
    [g3 (mk)]
    [g4 (mk)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [r4 (&mut g4)]
    [k r.k]
    [k2 r3.k]
    [k3 r4.k]
    [z (cond [(= n 0) k2] [(= n 1) k] [else k3])]
    (two (& z.v) (&mut g2.k.v))))

(define (mjoin-match [c0 : bool] [n : i64]) : i64
  (let
    [g1 (mk)]
    [g2 (mk)]
    [g3 (mk)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [k r.k]
    [k2 r3.k]
    [z
      (match n
        [0 k2]
        [_ k])]
    (two (& z.v) (&mut g1.k.v))))

(define (mjoin-enum-if [c0 : bool] [c1 : bool]) : i64
  (let
    [g1 (mk)]
    [g2 (mk)]
    [g3 (mk)]
    [r
      (if c0
        (&mut g1)
        (&mut g2))]
    [r3 (&mut g3)]
    [m r.e]
    [m2 r3.e]
    (match (if c1
      m
      m2)
      [(Y b) (two (& b.v) (&mut g1.k.v))]
      [(N) 0])))

(define (inner-if [c : bool]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [hg1 (HG (H (& v1) (box 1)))]
    [hg2 (HG (H (& v2) (box 1)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z
      (if c
        h1
        h2)]
    [zr z.r]
    (two zr (&mut v1))))

(define (inner-cond [n : i64]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [v3 (mv)]
    [hg1 (HG (H (& v1) (box 1)))]
    [hg2 (HG (H (& v2) (box 1)))]
    [hg3 (HG (H (& v3) (box 1)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [rg3 (&mut hg3)]
    [h1 rg1.h]
    [h2 rg2.h]
    [h3 rg3.h]
    [z (cond [(= n 0) h1] [(= n 1) h2] [else h3])]
    [zr z.r]
    (two zr (&mut v3))))

(define (inner-match [n : i64]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [hg1 (HG (H (& v1) (box 1)))]
    [hg2 (HG (H (& v2) (box 1)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z
      (match n
        [0 h1]
        [_ h2])]
    [zr z.r]
    (two zr (&mut v2))))

(define (inner-mut-if [c : bool]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [hg1 (HMG (HM (&mut v1) (box 1)))]
    [hg2 (HMG (HM (&mut v2) (box 1)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z
      (if c
        h1
        h2)]
    (two (& (deref z.r)) (&mut v1))))

(define (inner-enum-if [c : bool]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [g1 (MG (M.P (H (& v1) (box 1))))]
    [g2 (MG (M.P (H (& v2) (box 1))))]
    [rg1 (&mut g1)]
    [rg2 (&mut g2)]
    [m1 rg1.m]
    [m2 rg2.m]
    (match (if c
      m1
      m2)
      [(P h) (two h.r (&mut v1))]
      [(Q) 0])))

(define (inner-enum-match [n : i64]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [g1 (MG (M.P (H (& v1) (box 1))))]
    [g2 (MG (M.P (H (& v2) (box 1))))]
    [rg1 (&mut g1)]
    [rg2 (&mut g2)]
    [m1 rg1.m]
    [m2 rg2.m]
    (match (match n
      [0 m1]
      [_ m2])
      [(P h) (two h.r (&mut v1))]
      [(Q) 0])))

(define (inner-held-mut-if [c : bool]) : i64
  (let
    [v1 (mv)]
    [v2 (mv)]
    [hg1 (HMG (HM (&mut v1) (box 1)))]
    [hg2 (HMG (HM (&mut v2) (box 1)))]
    [rg1 (&mut hg1)]
    [rg2 (&mut hg2)]
    [h1 rg1.h]
    [h2 rg2.h]
    [z
      (if c
        h1
        h2)]
    (two (& (deref z.r)) (&mut (deref h1.r)))))

(define (main) : i64
  0)