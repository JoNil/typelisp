;; #12863: valid neighbours of view_arena_enum_match_reject.tl: sequential
;; matches once earlier borrows end, writes through `&mut` into a boxed
;; reference-holder payload, and arena handle matches stay accepted.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct K
  (:lifetimes p)
  (v V))

(defenum EK
  (:lifetimes p)
  (Y (K p))
  (N))

(defenum EBK
  (:lifetimes p)
  (Y (Box (K p)))
  (N))

(defstruct R
  (:lifetimes p)
  (r (& p i64))
  (v V))

(defenum ER
  (:lifetimes p)
  (Y (Box (R p)))
  (N))

(defstruct G
  (:lifetimes p)
  (e (ER p)))

(defstruct M
  (:lifetimes p)
  (m (&mut p V))
  (n i64))

(defenum EM
  (:lifetimes p)
  (Y (Box (M p)))
  (N))

(defstruct GM
  (:lifetimes p)
  (e (EM p)))

(defenum EH
  (:lifetimes p)
  (Y (in p (&mut p V)))
  (N))

(define (val [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B n _) n]))

(define (arena-k-sequential [_o : (& (arena.Arena p))] [a : (in p (EK p))]) : i64
  (let
    [before : i64
      (match a
        [(Y k) (val (& k.v))]
        [(N) 0])]
    (begin
      (match a
        [(Y m) (set! m.v (V.B 13 1))]
        [(N) unit])
      (+
        before
        (match a
          [(Y k) (val (& k.v))]
          [(N) 0])))))

(define (arena-box-k-sequential [_o : (& (arena.Arena p))] [a : (in p (EBK p))]) : i64
  (let
    [before : i64
      (match a
        [(Y k) (val (& (deref k).v))]
        [(N) 0])]
    (begin
      (match a
        [(Y m) (set! (deref m).v (V.B 17 1))]
        [(N) unit])
      (+
        before
        (match a
          [(Y k) (val (& (deref k).v))]
          [(N) 0])))))

(define (mut-arena-box-ref-write
  [_o : (& (arena.Arena x))]
  [g : (&mut x (G x))]) : i64
  (begin
    (match g.e
      [(Y k) (set! (deref k).v (V.B 11 1))]
      [(N) unit])
    (match g.e
      [(Y k)
        (let
          [q k]
          (begin
            (set! (deref q).v (V.B (+ (val (& (deref q).v)) 2) 1))
            (val (& (deref q).v))))]
      [(N) 0])))

(define (mut-arena-box-mut-write
  [_o : (& (arena.Arena x))]
  [g : (&mut x (GM x))]) : i64
  (begin
    (match g.e
      [(Y k) (set! (deref (deref k).m) (V.B 19 1))]
      [(N) unit])
    (match g.e
      [(Y k) (val (& (deref (deref k).m)))]
      [(N) 0])))

(define (make-handle [a : (& (arena.Arena r))]) : (in r (&mut r V))
  (let
    [b (in-arena a (box (V.A (S (box 5) 1))))]
    (&mut (deref b))))

(defstruct GH
  (:lifetimes p)
  (h (EH p))
  (n i64))

(define (arena-handle-match [_o : (& (arena.Arena p))] [g : (&mut x (GH p))]) : i64
  (begin
    (match g.h
      [(Y h) (set! (deref h) (V.B 23 1))]
      [(N) unit])
    (match g.h
      [(Y h) (val (& (deref h)))]
      [(N) 0])))

(define (main) : i64
  (let
    [o (arena.make)]
    [i (in-arena (& o) (box (cast 3 : i64)))]
    [v (in-arena (& o) (box (V.A (S (box 5) 1))))]
    [g
      (in-arena
        (& o)
        (box (G (ER.Y (box (R (& (deref i)) (V.A (S (box 7) 1))))))))]
    [gm (in-arena (& o) (box (GM (EM.Y (box (M (&mut (deref v)) 1))))))]
    [gh (GH (EH.Y (make-handle (& o))) 1)]
    [bits : i64 0]
    (begin
      (when
        (=
          (arena-k-sequential
            (& o)
            (in-arena (& o) (EK.Y (K (V.A (S (box 7) 1))))))
          20)
        (set! bits (+ bits 1)))
      (when
        (=
          (arena-box-k-sequential
            (& o)
            (in-arena (& o) (EBK.Y (box (K (V.A (S (box 3) 1)))))))
          20)
        (set! bits (+ bits 2)))
      (when
        (= (mut-arena-box-ref-write (& o) (&mut (deref g))) 13)
        (set! bits (+ bits 4)))
      (when
        (= (mut-arena-box-mut-write (& o) (&mut (deref gm))) 19)
        (set! bits (+ bits 8)))
      (when (= (arena-handle-match (& o) (&mut gh)) 23) (set! bits (+ bits 16)))
      bits)))