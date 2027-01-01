;; #12873: a lambda may give a view its declared result names, a value it owns
;; or allocated in the active arena, and a Copy value read through a reference.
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

(defstruct R
  (:lifetimes p)
  (r (& p i64))
  (n i64))

(define (read-v [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 42 1)))

(define (view [g : (& x (G p))]) : (in x (Box (&mut p V)))
  g.b)

(define (captured-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda () : (in x (Box (&mut p V)))
          g.b)]
      [r (f)]
      (read-v (& (deref (deref r)))))))

(define (one-lifetime-view [g : (& x (G x))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda () : (in x (Box (&mut x V)))
          g.b)]
      [r (f)]
      (read-v (& (deref (deref r)))))))

(define (called-view [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        (view g))]
    [r (f)]
    (read-v (& (deref (deref r))))))

(define (parameter-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda ([q : (& w (G p))]) : (in w (Box (&mut p V)))
          q.b)]
      [r (f g)]
      (read-v (& (deref (deref r)))))))

(define (joined-view [g : (& x (G p))] [k : i64]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        (if (= k 1)
          g.b
          g.b))]
    [r (f)]
    (read-v (& (deref (deref r))))))

(define (reference [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (& x i64)
        (& g.n))]
    (deref (f))))

(define (copy-struct [q : (& x (R p))]) : i64
  (let
    [f
      (lambda () : (R p)
        (deref q))]
    [r (f)]
    (+ (deref r.r) r.n)))

(define (copy-reference [q : (& x (R p))]) : i64
  (let
    [f
      (lambda () : (& p i64)
        q.r)]
    (deref (f))))

(define (owned-in-arena [v : (&mut p V)]) : unit
  (with-arena
    z
    (let
      [f
        (lambda () : (Box (&mut p V))
          (box v))]
      (close (deref (f))))))

(define (owned-in-named-with-arena [v : (&mut p V)]) : unit
  (with-arena
    z
    (let
      [f : (-> (in z (Box (&mut p V))))
        (lambda () : (in z (Box (&mut p V)))
          (box v))]
      (close (deref (f))))))

(define (owned-in-named-in-arena [o : (& (arena.Arena r))] [v : (&mut p V)]) : unit
  (in-arena
    o
    (let
      [f : (-> (in r (Box (&mut p V))))
        (lambda () : (in r (Box (&mut p V)))
          (box v))]
      (close (deref (f))))))

(define (owned-parameter [v : (&mut p V)]) : unit
  (let
    [f
      (lambda ([o : (Box (&mut p V))]) : (Box (&mut p V))
        o)]
    [r (f (box v))]
    (close (deref r))))

(define (mixed-param-arena-capture
  [_o : (& (arena.Arena r))]
  [_d : (& r i64)]
  [q : (in r (Box (&mut p V)))]) : i64
  (let
    [f : (-> (in r (Box (&mut p V))))
      (lambda () : (in r (Box (&mut p V)))
        q)]
    [res (f)]
    (read-v (& (deref (deref res))))))

(define (mixed-param-arena-arg
  [_o : (& (arena.Arena r))]
  [_d : (& r i64)]
  [q : (in r (Box (&mut p V)))]) : i64
  (let
    [f
      (lambda ([w : (in r (Box (&mut p V)))]) : (in r (Box (&mut p V)))
        w)]
    [res (f q)]
    (read-v (& (deref (deref res))))))

(define (mixed-with-arena-box [v : (&mut p V)]) : i64
  (with-arena
    z
    (let
      [b (box (cast 1 : i64))]
      [d (& (deref b))]
      [f : (-> (in z (Box (&mut p V))))
        (lambda () : (in z (Box (&mut p V)))
          (begin
            d
            (box v)))]
      [res (f)]
      (read-v (& (deref (deref res)))))))

(define (mixed-param-arena-return
  [_o : (& (arena.Arena r))]
  [_d : (& r i64)]
  [q : (in r (Box (&mut p V)))]) : i64
  (let
    [f : (-> (in r (Box (&mut p V))))
      (lambda () : (in r (Box (&mut p V)))
        (return q))]
    [res (f)]
    (read-v (& (deref (deref res))))))

(define (main) : i64
  (let
    [o (arena.make)]
    [v (V.A (S (box 7) 1))]
    [w (V.A (S (box 9) 1))]
    [m1 (V.A (S (box 2) 1))]
    [m2 (V.A (S (box 3) 1))]
    [m3 (V.A (S (box 4) 1))]
    [m4 (V.A (S (box 5) 1))]
    [n : i64 5]
    [r (R (& n) 2)]
    [h (in-arena o (box (cast 1 : i64)))]
    [sum : i64 0]
    (let
      [g (G (box (&mut v)) 1)]
      [g2 (G (box (&mut w)) 3)]
      (set!
        sum
        (+
          (captured-view (& g))
          (one-lifetime-view (& g))
          (called-view (& g))
          (parameter-view (& g2))
          (joined-view (& g) 0)
          (reference (& g2))
          (copy-struct (& r))
          (copy-reference (& r)))))
    (set!
      sum
      (+
        sum
        (mixed-param-arena-capture
          (& o)
          (& (deref h))
          (in-arena o (box (&mut m1))))
        (mixed-param-arena-arg (& o) (& (deref h)) (in-arena o (box (&mut m2))))
        (mixed-with-arena-box (&mut m3))
        (mixed-param-arena-return
          (& o)
          (& (deref h))
          (in-arena o (box (&mut m4))))))
    (owned-in-arena (&mut v))
    (owned-in-named-with-arena (&mut v))
    (owned-in-named-in-arena (& o) (&mut v))
    (owned-parameter (&mut w))
    (if (= (+ (read-v (& v)) (read-v (& w))) 84)
      sum
      0)))