;; #12730: a `&mut` that leaves a view by a pattern keeps the view's rules: no write
;; through a `&` or a view of unknown owner, and none while what lies behind it
;; is borrowed. Each function but `main` has one error.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct M
  (:lifetimes p)
  (m (&mut p V))
  (n i64))

(defenum E
  (:lifetimes p)
  (Y (&mut p V))
  (N))

(defstruct G
  (:lifetimes p)
  (e (E p))
  (f (E p)))

(defstruct H
  (:lifetimes p)
  (t (M p))
  (n i64))

(defstruct W
  (:lifetimes p)
  (h (H p))
  (n i64))

(define (new) : V
  (V.B 4096 1))

(define (lend [v : (&mut V)]) : unit
  (set! (deref v) (new)))

(define (shared-let [g : (& x (G p))]) : unit
  (match (let
    [z g.e]
    z)
    [(Y m) (set! (deref m) (new))]
    [_ unit]))

(define (shared-names [g : (& x (G p))] [c : bool]) : unit
  (match g.e
    [(Y k)
      (let
        [m
          (if c
            k
            k)]
        (set! (deref m) (new)))]
    [_ unit]))

(define (joined [g : (&mut x (G p))] [c : bool]) : unit
  (match (if c
    g.e
    g.f)
    [(Y m) (lend (&mut (deref m)))]
    [_ unit]))

(define (live [g : (&mut x (G p))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k))
        [(A s)
          (begin
            (let
              [z g.e]
              (match z
                [(Y m) (set! (deref m) (new))]
                [_ unit]))
            (deref s.n))]
        [_ 0])]
    [_ 0]))

(define (live-held [h : (&mut x (H p))]) : i64
  (match (& (deref h.t.m))
    [(A s)
      (begin
        (match h.t
          [(M m _) (set! (deref m) (new))])
        (deref s.n))]
    [_ 0]))

(define (live-within [w : (&mut x (W p))]) : i64
  (match (& (deref w.h.t.m))
    [(A s)
      (begin
        (match w.h
          [(H t _) (set! (deref t.m) (new))])
        (deref s.n))]
    [_ 0]))

(define (main) : i64
  0)