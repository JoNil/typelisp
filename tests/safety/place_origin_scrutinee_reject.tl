;; #12909: reading a writable view binder through wrapper or control-flow forms
;; preserves borrow provenance on its referent, so aliasing a shared borrow from
;; the wrapped view with a mutable borrow of the same place is rejected (E0207),
;; and borrowing a wrapper form directly is rejected. Each function from
;; `begin-scrutinee` on except `main` has one error.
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

(define (two [v : (& x V)] [w : (&mut y V)]) : i64
  (match v
    [(A s)
      (let
        [q (& s.n)]
        (begin
          (set! (deref w) (V.B 1234567 1))
          (deref (deref q))))]
    [(B q _) q]))

(define (begin-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (begin
          ;; lint-allow: no-effect -- tests view provenance through begin.
          1
          m)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (let-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (let
          [z m]
          z)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (if-scrutinee [g : (&mut x G)] [c : bool]) : i64
  (let
    [m g.e]
    [m2 g.e2]
    (match m
      [(Y a)
        (match (if c
          m
          m2)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (match-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (match 1
          [_ m])
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (with-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (with ([_h 1 noop]) m)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (with-arena-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (with-arena r m)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (in-arena-scrutinee [g : (&mut x G)]) : i64
  (let
    [ar (arena.make)]
    [m g.e]
    (match m
      [(Y a)
        (match (in-arena (& ar) m)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (unsafe-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match ;; lint-allow: unused-unsafe -- tests view provenance through unsafe.
          (unsafe
            m)
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (ann-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (match (ann m : (in x E))
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (nested-wrapper-scrutinee [g : (&mut x G)] [c : bool]) : i64
  (let
    [m g.e]
    [m2 g.e2]
    (match m
      [(Y a)
        (match (begin
          ;; lint-allow: no-effect -- tests nested wrappers around a view.
          1
          (with
            ([_h 2 noop])
            (let
              [z
                (if c
                  m
                  m2)]
              z)))
          [(Y b) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (reversed-begin-scrutinee [g : (&mut x G)]) : i64
  (let
    [m g.e]
    (match (begin
      ;; lint-allow: no-effect -- tests outer wrapped match vs inner direct match.
      1
      m)
      [(Y b)
        (match m
          [(Y a) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (let-if-enum-join [g : (&mut x G)] [c : bool]) : i64
  (let
    [m g.e]
    [m2 g.e2]
    (match m
      [(Y a)
        (let
          [z
            (if c
              m
              m2)]
          (match z
            [(Y b) (two (& b.v) (&mut a.v))]
            [(N) 1]))]
      [(N) 0])))

(define (let-if-struct-join [g : (&mut x G)] [c : bool]) : i64
  (let
    [k g.k]
    [k2 g.k2]
    [z
      (if c
        k
        k2)]
    (two (& z.v) (&mut k.v))))

(define (let-if-box-join [g : (&mut x G)] [c : bool]) : i64
  (let
    [b g.k.b]
    [b2 g.k2.b]
    [z
      (if c
        b
        b2)]
    (two (& (deref z)) (&mut (deref b)))))

(define (borrow-begin-shared [g : (&mut x G)]) : i64
  (let
    [m g.e]
    [r
      (&
        (begin
          ;; lint-allow: no-effect -- tests borrowing a begin wrapper.
          1
          m))]
    (match r
      [(Y k) k.n]
      [(N) 0])))

(define (borrow-begin-mut [g : (&mut x G)]) : i64
  (let
    [m g.e]
    [r
      (&mut
        (begin
          ;; lint-allow: no-effect -- tests mutably borrowing a begin wrapper.
          1
          m))]
    (match r
      [(Y k) k.n]
      [(N) 0])))

(define (borrow-begin-call-arg [g : (&mut x G)]) : i64
  (two
    (&
      (begin
        ;; lint-allow: no-effect -- tests borrowing a wrapped field in call arg.
        1
        g.k.v))
    (&mut g.k.v)))

(define (let-in-arena-enum-alias [g : (&mut x G)]) : i64
  (let
    [ar (arena.make)]
    [m g.e]
    (match m
      [(Y a)
        (let
          [z (in-arena (& ar) m)]
          (match z
            [(Y b) (two (& b.v) (&mut a.v))]
            [(N) 1]))]
      [(N) 0])))

(define (let-in-arena-struct-alias [g : (&mut x G)]) : i64
  (let
    [ar (arena.make)]
    [k g.k]
    [z (in-arena (& ar) k)]
    (two (& z.v) (&mut k.v))))

(define (let-mixed-if-left-alias [g : (&mut x G)] [c : bool]) : i64
  (let
    [m g.e]
    (match m
      [(Y a)
        (let
          [z
            (if c
              m
              g.e2)]
          (match z
            [(Y b) (two (& b.v) (&mut a.v))]
            [(N) 1]))]
      [(N) 0])))

(define (let-mixed-if-right-alias [g : (&mut x G)] [c : bool]) : i64
  (let
    [m g.e]
    [z
      (if c
        m
        g.e2)]
    (match z
      [(Y b)
        (match g.e2
          [(Y a) (two (& b.v) (&mut a.v))]
          [(N) 1])]
      [(N) 0])))

(define (let-mixed-if-struct-alias [g : (&mut x G)] [c : bool]) : i64
  (let
    [k g.k]
    [z
      (if c
        k
        g.k2)]
    (two (& z.v) (&mut k.v))))

(define (main) : i64
  0)