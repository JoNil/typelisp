;; #12871, #12873: valid neighbours for `with` on owned/mutable `&mut` and
;; lambdas returning owned values or read-only views inside `with-arena`.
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
  (b (Box (&mut p V)))
  (k EK)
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

(define (ok-lambda-owned-in-arena [v : (&mut p V)]) : i64
  (begin
    (with-arena
      z
      (let
        [f
          (lambda () : (Box (&mut p V))
            (box v))]
        (close-to (deref (f)))))
    0))

(define (ok-lambda-param-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda ([h : (& x (G p))]) : (in x (Box (&mut p V)))
          h.b)]
      [r (f g)]
      (read-v (& (deref (deref r)))))))

(define (ok-lambda-capture-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda () : (in x (Box (&mut p V)))
          g.b)]
      [r (f)]
      (read-v (& (deref (deref r)))))))

(define (ok-lambda-capture-same-lifetime-view [g : (& x (G x))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda () : (in x (Box (&mut x V)))
          g.b)]
      [r (f)]
      (read-v (& (deref (deref r)))))))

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
      [v2 (V.A (S (box 9) 1))]
      (begin
        (let
          [g (G (E.Y (&mut v1)) (box (&mut v2)) (EK.Y (K (box 1) 5)) 1)]
          (ok-with-mut-ref-match (&mut g))
          (when (= (ok-with-copy-field (& g)) 5) (set! bits (+ bits 8)))
          (when (= (ok-lambda-param-view (& g)) 9) (set! bits (+ bits 16)))
          (when
            (and
              (= (ok-lambda-capture-view (& g)) 9)
              (= (ok-lambda-capture-same-lifetime-view (& g)) 9))
            (set! bits (+ bits 32))))
        (when (= (read-v (& v1)) 42) (set! bits (+ bits 4)))))
    (let
      [v3 (V.A (S (box 3) 1))]
      (ok-lambda-owned-in-arena (&mut v3))
      (when (= (read-v (& v3)) 42) (set! bits (+ bits 64))))
    bits))