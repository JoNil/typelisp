;; #12730, #12842: the valid neighbours of view_behind_write_reject.tl and
;; view_handle_write_reject.tl: the owner is known and no borrow is live, so the
;; write reaches the owner. Each check adds its bit; 63 is right.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct K
  (v V)
  (n i64))

(defstruct M
  (:lifetimes p)
  (m (&mut p V))
  (n i64))

(defenum EK
  (Y K)
  (N))

(defenum EB
  (Y (Box V))
  (N))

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
  (k EK)
  (b EB)
  (m (EM p)))

(defstruct GH
  (:lifetimes p)
  (h (EH p))
  (n i64))

(define (new [n : i64]) : V
  (V.B n 1))

(define (value [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B n _) n]))

(define (lend [v : (&mut V)]) : unit
  (set! (deref v) (new 5)))

(define (struct-written [g : (&mut x (G p))]) : i64
  (begin
    (let
      [z g.k]
      (match z
        [(Y k)
          (begin
            (lend (&mut k.v))
            (set! k.n 6))]
        [(N) unit]))
    (match g.k
      [(Y k) (+ (value (& k.v)) k.n)]
      [(N) 0])))

(define (box-replaced [g : (&mut x (G p))]) : i64
  (begin
    (let
      [z g.b]
      (match z
        [(Y b)
          (let
            [_o (replace! b (box (new 7)))]
            unit)]
        [(N) unit]))
    (match g.b
      [(Y b) (value (& (deref b)))]
      [(N) 0])))

(define (held-written [g : (&mut x (G p))]) : i64
  (begin
    (let
      [z g.m]
      (match z
        [(Y h) (set! (deref h.m) (new 8))]
        [(N) unit]))
    (match g.m
      [(Y h) (value (& (deref h.m)))]
      [(N) 0])))

(define (handle-lent [_a : (& (arena.Arena p))] [g : (&mut x (GH p))]) : i64
  (begin
    (match g.h
      [(Y m) (lend (&mut (deref m)))]
      [(N) unit])
    (match g.h
      [(Y m) (value (& (deref m)))]
      [(N) 0])))

(define (handle-replaced [_a : (& (arena.Arena p))] [g : (&mut x (GH p))]) : i64
  (match g.h
    [(Y m)
      (let
        [old (replace! (deref m) (new 9))]
        (+ (* 10 (value (& old))) (value (& (deref m)))))]
    [(N) 0]))

(define (make-handle [a : (& (arena.Arena r))]) : (in r (&mut r V))
  (let
    [b (in-arena a (box (V.A (S (box 1) 1))))]
    (&mut (deref b))))

(define (main) : i64
  (let
    [a (arena.make)]
    [v (V.A (S (box 1) 1))]
    [bits : i64 0]
    (begin
      (let
        [g
          (G
            (EK.Y (K (V.A (S (box 1) 1)) 1))
            (EB.Y (box (V.A (S (box 1) 1))))
            (EM.Y (M (&mut v) 1)))]
        (begin
          (when (= (struct-written (&mut g)) 11) (set! bits (+ bits 1)))
          (when (= (box-replaced (&mut g)) 7) (set! bits (+ bits 2)))
          (when (= (held-written (&mut g)) 8) (set! bits (+ bits 4)))))
      (when (= (value (& v)) 8) (set! bits (+ bits 8)))
      (let
        [g (GH (EH.Y (make-handle (& a))) 1)]
        (begin
          (when (= (handle-lent (& a) (&mut g)) 5) (set! bits (+ bits 16)))
          (when (= (handle-replaced (& a) (&mut g)) 59) (set! bits (+ bits 32)))))
      bits)))