;; #12871: `with` cleanup writes through its owned binding, so binding a `&mut`
;; (or a struct/tuple/box/handle keeping a view's route) obeys the view's rules.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defenum E
  (:lifetimes p)
  (Y (&mut p V))
  (N))

(defstruct M
  (:lifetimes p)
  (m (&mut p V))
  (n i64))

(defenum EM
  (:lifetimes p)
  (Y (M p))
  (N))

(defenum EH
  (:lifetimes p)
  (Y (in p (&mut p V)))
  (N))

(defstruct G
  (:lifetimes p)
  (e (E p))
  (m (EM p))
  (h (EH p))
  (n i64))

(defstruct GA
  (:lifetimes r p)
  (ab (in r (Box (E p))))
  (n i64))

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (close-m [m : (M p)]) : unit
  (set! (deref m.m) (V.B 1234567 1)))

(define (close-t [t : (Tuple (&mut x V) i64)]) : unit
  (set! (deref (tuple-ref t 0)) (V.B 1234567 1)))

(define (close-b [b : (Box (&mut p V))]) : unit
  (set! (deref (deref b)) (V.B 1234567 1)))

(define (shared-repro [g : (& x (G p))]) : i64
  (match (& g.e)
    [(Y l)
      (match (& (deref (deref l)))
        [(A s)
          (begin
            (match g.e
              [(Y m) (with ([_k m close]) unit)]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (mut-live-borrow [g : (&mut x (G p))]) : i64
  (match (& g.e)
    [(Y l)
      (match (& (deref (deref l)))
        [(A s)
          (begin
            (match g.e
              [(Y m) (with ([_k m close]) unit)]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (mut-inner-borrow [g : (&mut x (G p))]) : i64
  (match g.e
    [(Y m)
      (with
        ([_k m close])
        (match (& g.e)
          [(Y l)
            (match (& (deref (deref l)))
              [(A s) (deref s.n)]
              [_ 90])]
          [(N) 0]))]
    [(N) 0]))

(define (nested-with [g : (&mut x (G p))]) : unit
  (match g.e
    [(Y m1)
      (with
        ([_k1 m1 close])
        (match g.e
          [(Y m2) (with ([_k2 m2 close]) unit)]
          [(N) unit]))]
    [(N) unit]))

(define (let-copy [g : (& x (G p))]) : unit
  (match g.e
    [(Y m)
      (let
        [x m]
        (with ([_k x close]) unit))]
    [(N) unit]))

(define (if-join-views [g : (& x (G p))] [g2 : (& x (G p))] [c : bool]) : unit
  (match g.e
    [(Y m1)
      (match g2.e
        [(Y m2)
          (with
            ([_k
                (if c
                  m1
                  m2)
                close])
            unit)]
        [(N) unit])]
    [(N) unit]))

(define (if-join-owned [g : (& x (G p))] [c : bool]) : unit
  (match g.e
    [(Y m1)
      (let
        [v (V.B 1 1)]
        (with
          ([_k
              (if c
                m1
                (&mut v))
              close])
          unit))]
    [(N) unit]))

(define (inside-with-arena [g : (& x (G p))]) : unit
  (with-arena
    z
    (match g.e
      [(Y m) (with ([_k m close]) unit)]
      [(N) unit])))

(define (move-aware [g : (& x (G p))] [c : bool]) : unit
  (match g.e
    [(Y m)
      (with
        ([k m close])
        (if c
          (close k)
          unit))]
    [(N) unit]))

(define (struct-view [g : (& x (G p))]) : unit
  (match g.m
    [(Y s) (with ([_k s close-m]) unit)]
    [(N) unit]))

(define (struct-field [g : (& x (G p))]) : unit
  (match g.m
    [(Y s) (with ([_k s.m close]) unit)]
    [(N) unit]))

(define (struct-wrap [g : (& x (G p))]) : unit
  (match g.e
    [(Y m) (with ([_k (M m 1) close-m]) unit)]
    [(N) unit]))

(define (tuple-wrap [g : (& x (G p))]) : unit
  (match g.e
    [(Y m) (with ([_k (tuple m 1) close-t]) unit)]
    [(N) unit]))

(define (box-wrap [g : (& x (G p))]) : unit
  (match g.e
    [(Y m) (with ([_k (box m) close-b]) unit)]
    [(N) unit]))

(define (arena-handle [_a : (& (arena.Arena p))] [g : (& x (G p))]) : unit
  (match g.h
    [(Y m) (with ([_k m close]) unit)]
    [(N) unit]))

(define (assign-field [g : (& x (G p))] [k : (&mut p V)]) : unit
  (match g.m
    [(Y s)
      (begin
        (set! k s.m)
        (close k))]
    [(N) unit]))

(define (arena-box-view-mut [_a : (& (arena.Arena r))] [g : (& x (GA r p))]) : unit
  (match (deref g.ab)
    [(Y m) (with ([_k m close]) unit)]
    [(N) unit]))

(define (arena-box-local-live [a : (& (arena.Arena r))]) : i64
  (let
    [v (V.A (S (box 7) 1))]
    [h (in-arena a (box (E.Y (&mut v))))]
    (match (& (deref h))
      [(Y l)
        (match (& (deref (deref l)))
          [(A s)
            (begin
              (match (deref h)
                [(Y m) (with ([_k m close]) unit)]
                [(N) unit])
              (deref s.n))]
          [_ 90])]
      [(N) 0])))

(define (loop-shared-with [g : (& x (G p))]) : unit
  (let
    [i : i64 0]
    (while (< i 2)
      (match g.e
        [(Y m) (with ([_k m close]) unit)]
        [(N) unit])
      (set! i (+ i 1)))))

(define (main) : i64
  0)