;; #12909 valid neighbours: non-conflicting matches over wrapped view scrutinees
;; (`begin`, `let`, `if`, `match`, `with`, `with-arena`, `in-arena`, `unsafe`,
;; `ann`), both as concurrent shared reads and followed by post-borrow mutation.
(import stdlib.arena)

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
  (e2 E)
  (k K)
  (k2 K)
  (n i64))

(define (noop [_x : i64]) : unit
  unit)

(define (val [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (disjoint-reads [g : (&mut x G)] [c : bool]) : i64
  (let
    [ar (arena.make)]
    [m g.e]
    [m2 g.e2]
    (match m
      [(Y a)
        (let
          [s1 : i64
            (match (begin
              ;; lint-allow: no-effect -- tests shared read through begin wrapper.
              1
              m)
              [(Y b) (+ (val (& a.v)) (val (& b.v)))]
              [(N) 0])]
          [s2 : i64
            (match (let
              [z m]
              z)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s3 : i64
            (match (with ([_h 1 noop]) m)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s4 : i64
            (match (ann m : (in x E))
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s5 : i64
            (match (if c
              m
              m2)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s6 : i64
            (match (match 1
              [_ m])
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s7 : i64
            (match ;; lint-allow: unused-unsafe -- tests shared read through unsafe.
              (unsafe
                m)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s8 : i64
            (match (with-arena r m)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          [s9 : i64
            (match (in-arena (& ar) m)
              [(Y b) (val (& b.v))]
              [(N) 0])]
          (+ s1 (+ s2 (+ s3 (+ s4 (+ s5 (+ s6 (+ s7 (+ s8 s9)))))))))]
      [(N) 0])))

(define (post-borrow-mutate [g : (&mut x G)]) : i64
  (let
    [m g.e]
    [before : i64
      (match (begin
        ;; lint-allow: no-effect -- tests mutation after wrapped borrow ends.
        1
        m)
        [(Y b) (val (& b.v))]
        [(N) 0])]
    (begin
      (match m
        [(Y a) (set! a.v (V.B (+ before 5) 1))]
        [(N) unit])
      (match (let
        [z m]
        z)
        [(Y b) (val (& b.v))]
        [(N) 0]))))

(define (struct-join-read [g : (&mut x G)] [c : bool]) : i64
  (let
    [k g.k]
    [k2 g.k2]
    [z
      (if c
        k
        k2)]
    (+ (val (& z.v)) (val (& k.v)))))

(define (let-in-arena-views [g : (&mut x G)]) : i64
  (let
    [ar (arena.make)]
    [m g.e]
    [k g.k]
    [b g.k.b]
    [ze (in-arena (& ar) m)]
    [zk (in-arena (& ar) k)]
    [zb (in-arena (& ar) b)]
    [ve : i64
      (match ze
        [(Y y) (val (& y.v))]
        [(N) 0])]
    (+ ve (+ (val (& zk.v)) (val (& (deref zb)))))))

(define (cond-and-mixed-joins
  [g1 : (&mut x G)]
  [g2 : (& y G)]
  [c1 : bool]
  [c2 : bool]
  [t : i64]) : i64
  (let
    [m g1.e]
    [m2 g1.e2]
    [ms g2.e]
    [k1 g1.k]
    [k2 g1.k2]
    [k3 g2.k]
    [z1 (cond [c1 m] [c2 m2] [else g1.e])]
    [z2 (cond [c1 k1] [c2 k2] [else k3])]
    [z3
      (if c1
        m
        g1.e2)]
    [z4
      (if c1
        k1
        g1.k2)]
    [z5
      (match t
        [0 m]
        [_ g1.e2])]
    [z6
      (if c2
        m
        ms)]
    [v1 : i64
      (match z1
        [(Y b) (val (& b.v))]
        [(N) 0])]
    [v3 : i64
      (match z3
        [(Y b) (val (& b.v))]
        [(N) 0])]
    [v5 : i64
      (match z5
        [(Y b) (val (& b.v))]
        [(N) 0])]
    [v6 : i64
      (match z6
        [(Y b) (val (& b.v))]
        [(N) 0])]
    (+ v1 (+ (val (& z2.v)) (+ v3 (+ (val (& z4.v)) (+ v5 v6)))))))

(define (main) : i64
  (let
    [g
      (G
        (E.Y (K (V.A (S (box 7) 1)) (box (V.B 1 1)) 1))
        (E.Y (K (V.A (S (box 11) 1)) (box (V.B 1 1)) 1))
        (K (V.A (S (box 3) 1)) (box (V.B 2 1)) 1)
        (K (V.A (S (box 5) 1)) (box (V.B 2 1)) 1)
        1)]
    [g2
      (G
        (E.Y (K (V.A (S (box 13) 1)) (box (V.B 1 1)) 1))
        (E.Y (K (V.A (S (box 17) 1)) (box (V.B 1 1)) 1))
        (K (V.A (S (box 19) 1)) (box (V.B 2 1)) 1)
        (K (V.A (S (box 23) 1)) (box (V.B 2 1)) 1)
        1)]
    [r1 : i64 (disjoint-reads (&mut g) true)]
    [r2 : i64 (post-borrow-mutate (&mut g))]
    [r3 : i64 (struct-join-read (&mut g) false)]
    [r4 : i64 (let-in-arena-views (&mut g))]
    [r5 : i64 (cond-and-mixed-joins (&mut g) (& g2) false true 0)]
    (if (and (= r1 70) (= r2 12) (= r3 8) (= r4 17) (= r5 56))
      42
      1)))