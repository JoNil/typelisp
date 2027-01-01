;; #12873: accepted neighbors for compound arena carriers with lambdas and
;; closures: owned allocations in compound-carrier arenas, distinct-lifetime
;; views, mixed-lifetime read-only views of owned arena values, and reference
;; structs alongside compound arena carriers.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct G
  (:lifetimes p)
  (b (Box (&mut p V)))
  (n i64))

(defstruct Hold
  (:lifetimes a r)
  (ar (& a (arena.Arena r))))

(defenum EHoldPair
  (:lifetimes a r)
  (Left (& a (arena.Arena r)))
  (Right (& a (arena.Arena r))))

(defstruct Outer
  (:lifetimes a r)
  (inner (Tuple (EHoldPair a r) (Array (Hold a r) 1))))

(defmacro (define-generic-holder [name : Expr]) : Decls
  `(begin
    (defstruct ,name
      (:lifetimes a r)
      (ar (& a (arena.Arena r))))))

(define-generic-holder GenHold)

(defstruct RefBox
  (:lifetimes r)
  (p (& r i64)))

(define (read-v [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 4 1)))

(define (param-hold-owned [h : (Hold b r)] [_d : (& r i64)] [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (Hold b r)] [_d2 : (& r i64)]) : (in r (Box (&mut p V)))
        (in-arena h2.ar (box v)))]
    (close (deref (f h _d)))))

(define (param-tuple-owned
  [h : (Tuple (& b (arena.Arena r)) i64)]
  [_d : (& r i64)]
  [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (Tuple (& b (arena.Arena r)) i64)] [_d2 : (& r i64)]) : (in
          r
          (Box (&mut p V)))
        (in-arena (tuple-ref h2 0) (box v)))]
    (close (deref (f h _d)))))

(define (param-enum-owned
  [h : (EHoldPair b r)]
  [_d : (& r i64)]
  [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (EHoldPair b r)] [_d2 : (& r i64)]) : (in
          r
          (Box (&mut p V)))
        (match h2
          [(Left ar) (in-arena ar (box v))]
          [(Right ar) (in-arena ar (box v))]))]
    (close (deref (f h _d)))))

(define (param-array-owned
  [h : (Array (& b (arena.Arena r)) 1)]
  [_d : (& r i64)]
  [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (Array (& b (arena.Arena r)) 1)] [_d2 : (& r i64)]) : (in
          r
          (Box (&mut p V)))
        (in-arena (array-ref h2 0) (box v)))]
    (close (deref (f h _d)))))

(define (param-box-owned
  [h : (Box (& b (arena.Arena r)))]
  [_d : (& r i64)]
  [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (Box (& b (arena.Arena r)))] [_d2 : (& r i64)]) : (in
          r
          (Box (&mut p V)))
        (in-arena (deref h2) (box v)))]
    (close (deref (f h _d)))))

(define (param-nested-owned [h : (Outer b r)] [_d : (& r i64)] [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (Outer b r)] [_d2 : (& r i64)]) : (in r (Box (&mut p V)))
        (in-arena (array-ref (tuple-ref h2.inner 1) 0).ar (box v)))]
    (close (deref (f h _d)))))

(define (param-generic-owned
  [h : (GenHold b r)]
  [_d : (& r i64)]
  [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([h2 : (GenHold b r)] [_d2 : (& r i64)]) : (in r (Box (&mut p V)))
        (in-arena h2.ar (box v)))]
    (close (deref (f h _d)))))

(define (free-hold-owned [h : (Hold b r)] [v : (&mut p V)]) : unit
  (let
    [f
      (lambda () : (in r (Box (&mut p V)))
        (in-arena h.ar (box v)))]
    (close (deref (f)))))

(define (free-hold-mixed-read
  [_h : (Hold b r)]
  [_d : (& r i64)]
  [q : (in r (Box (&mut p V)))]) : i64
  (let
    [f
      (lambda () : (in r (Box (&mut p V)))
        q)]
    [res (f)]
    (read-v (& (deref (deref res))))))

(define (nested-lambda-hold-owned [h : (Hold b r)] [v : (&mut p V)]) : unit
  (let
    [outer
      (lambda () : unit
        (let
          [f
            (lambda () : (in r (Box (&mut p V)))
              (in-arena h.ar (box v)))]
          (close (deref (f)))))]
    (outer)))

(define (distinct-hold-and-view [h : (Hold a r)] [g : (& x (G p))]) : i64
  (let
    [_b (in-arena h.ar (box 1))]
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    [res (f)]
    (read-v (& (deref (deref res))))))

(define (hold-refbox-ok [_h : (Hold a r)] [x : (& r i64)]) : (RefBox r)
  (RefBox x))

(define (main) : i64
  (let
    [o (arena.make)]
    [d (in-arena o (box (cast 3 : i64)))]
    [v1 (V.A (S (box 1) 1))]
    [v2 (V.A (S (box 1) 1))]
    [v3 (V.A (S (box 1) 1))]
    [v4 (V.A (S (box 1) 1))]
    [v5 (V.A (S (box 1) 1))]
    [v6 (V.A (S (box 1) 1))]
    [v7 (V.A (S (box 1) 1))]
    [v8 (V.A (S (box 1) 1))]
    [v9 (V.A (S (box 1) 1))]
    [v10 (V.A (S (box 2) 1))]
    [v11 (V.A (S (box 3) 1))]
    [g (G (box (&mut v11)) 1)]
    [outer (Outer (tuple (EHoldPair.Left (& o)) (array (Hold (& o)))))]
    [rb (hold-refbox-ok (Hold (& o)) (& (deref d)))]
    (param-hold-owned (Hold (& o)) (& (deref d)) (&mut v1))
    (param-tuple-owned (tuple (& o) 0) (& (deref d)) (&mut v2))
    (param-enum-owned (EHoldPair.Left (& o)) (& (deref d)) (&mut v3))
    (param-array-owned (array (& o)) (& (deref d)) (&mut v4))
    (param-box-owned (box (& o)) (& (deref d)) (&mut v5))
    (param-nested-owned outer (& (deref d)) (&mut v6))
    (param-generic-owned (GenHold (& o)) (& (deref d)) (&mut v7))
    (free-hold-owned (Hold (& o)) (&mut v8))
    (nested-lambda-hold-owned (Hold (& o)) (&mut v9))
    (+
      (read-v (& v1))
      (+
        (read-v (& v2))
        (+
          (read-v (& v3))
          (+
            (read-v (& v4))
            (+
              (read-v (& v5))
              (+
                (read-v (& v6))
                (+
                  (read-v (& v7))
                  (+
                    (read-v (& v8))
                    (+
                      (read-v (& v9))
                      (+
                        (free-hold-mixed-read
                          (Hold (& o))
                          (& (deref d))
                          (in-arena o (box (&mut v10))))
                        (+
                          (distinct-hold-and-view (Hold (& o)) (& g))
                          (deref rb.p))))))))))))))