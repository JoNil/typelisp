;; #12871: valid neighbours for `with` on owned/mutable `&mut`, Copy fields of
;; shared views, loops over mutable views, and arena-box mutable views.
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

(defstruct K
  (b (Box i64))
  (n i64))

(defenum EK
  (Y K)
  (N))

(defstruct G
  (:lifetimes p)
  (e (E p))
  (k EK)
  (n i64))

(defstruct GA
  (:lifetimes r p)
  (ab (in r (Box (E p))))
  (n i64))

(define (close-to [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 42 1)))

(define (close-i64 [_n : i64]) : unit
  unit)

(define (read-v [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (ok-with-owned-mut) : i64
  (let
    [v (V.A (S (box 7) 1))]
    (begin
      (with ([_k (&mut v) close-to]) unit)
      (read-v (& v)))))

(define (ok-with-mut-param [v : (&mut p V)]) : unit
  (with ([_k v close-to]) unit))

(define (ok-with-mut-ref-match [g : (&mut x (G p))]) : unit
  (match g.e
    [(Y m) (with ([_k m close-to]) unit)]
    [(N) unit]))

(define (ok-with-copy-field [g : (& x (G p))]) : i64
  (match g.k
    [(Y s)
      (begin
        (with ([_k s.n close-i64]) unit)
        s.n)]
    [(N) 0]))

(define (ok-with-loop-owned-mut) : i64
  (let
    [v (V.A (S (box 7) 1))]
    [i : i64 0]
    (while (< i 2)
      (with ([_k (&mut v) close-to]) unit)
      (set! i (+ i 1)))
    (read-v (& v))))

(define (ok-with-loop-copy-field [g : (& x (G p))]) : i64
  (let
    [acc : i64 0]
    [i : i64 0]
    (while (< i 2)
      (match g.k
        [(Y s)
          (begin
            (with ([_k s.n close-i64]) unit)
            (set! acc (+ acc s.n)))]
        [(N) unit])
      (set! i (+ i 1)))
    acc))

(define (ok-with-mut-arena-box
  [_a : (& (arena.Arena r))]
  [g : (&mut x (GA r p))]) : unit
  (match (deref g.ab)
    [(Y m) (with ([_k m close-to]) unit)]
    [(N) unit]))

(define (main) : i64
  (let
    [bits : i64 0]
    (when (= (ok-with-owned-mut) 42) (set! bits (+ bits 1)))
    (let
      [v (V.A (S (box 7) 1))]
      (ok-with-mut-param (&mut v))
      (when (= (read-v (& v)) 42) (set! bits (+ bits 2))))
    (let
      [v1 (V.A (S (box 7) 1))]
      (begin
        (let
          [g (G (E.Y (&mut v1)) (EK.Y (K (box 1) 5)) 1)]
          (ok-with-mut-ref-match (&mut g))
          (when (= (ok-with-copy-field (& g)) 5) (set! bits (+ bits 8))))
        (when (= (read-v (& v1)) 42) (set! bits (+ bits 4)))))
    (when (= (ok-with-loop-owned-mut) 42) (set! bits (+ bits 16)))
    (let
      [v2 (V.A (S (box 7) 1))]
      (let
        [g (G (E.Y (&mut v2)) (EK.Y (K (box 1) 5)) 1)]
        (when (= (ok-with-loop-copy-field (& g)) 10) (set! bits (+ bits 32)))))
    (let
      [v3 (V.A (S (box 7) 1))]
      (begin
        (let
          [a (arena.make)]
          (let
            [ga (GA (in-arena a (box (E.Y (&mut v3)))) 1)]
            (ok-with-mut-arena-box (& a) (&mut ga))))
        (when (= (read-v (& v3)) 42) (set! bits (+ bits 64)))))
    bits))