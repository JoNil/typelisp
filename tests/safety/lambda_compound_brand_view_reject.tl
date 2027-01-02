;; #12873: compound arena carriers (struct, enum, tuple, array, box, ref,
;; nested, comptime-generated) mixed with a shared reference of the same
;; lifetime must never let a lambda or closure return a borrowed view as owned.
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

(defenum EHold
  (:lifetimes a r)
  (Has (& a (arena.Arena r)))
  (Empty))

(defstruct Outer
  (:lifetimes a r)
  (inner (Tuple (EHold a r) (Array (Hold a r) 1))))

(defmacro (define-generic-holder [name : Expr]) : Decls
  `(begin
    (defstruct ,name
      (:lifetimes a r)
      (ar (& a (arena.Arena r))))))

(define-generic-holder GenHold)

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (view [g : (& x (G p))]) : (in x (Box (&mut p V)))
  g.b)

(define (free-hold-capture [h : (Hold a x)] [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena h.ar (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-tuple-capture
  [h : (Tuple (& a (arena.Arena x)) i64)]
  [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena (tuple-ref h 0) (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-enum-capture [h : (EHold a x)] [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (match h
      [(Has ar)
        (let
          [_b (in-arena ar (box 1))]
          (match (& (deref (deref g.b)))
            [(A s)
              (begin
                (close (deref (f)))
                (deref s.n))]
            [_ 90]))]
      [(Empty) 90])))

(define (free-array-capture
  [h : (Array (& a (arena.Arena x)) 1)]
  [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena (array-ref h 0) (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-box-capture [h : (Box (& a (arena.Arena x)))] [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena (deref h) (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-nested-carrier-capture [h : (Outer a x)] [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena (array-ref (tuple-ref h.inner 1) 0).ar (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-generic-carrier-capture [h : (GenHold a x)] [g : (& x (G p))]) : i64
  (let
    [f
      (lambda () : (in x (Box (&mut p V)))
        g.b)]
    (let
      [_b (in-arena h.ar (box 1))]
      (match (& (deref (deref g.b)))
        [(A s)
          (begin
            (close (deref (f)))
            (deref s.n))]
        [_ 90]))))

(define (free-nested-lambda-hold [h : (Hold a x)] [g : (& x (G p))]) : i64
  (let
    [outer
      (lambda () : i64
        (let
          [f
            (lambda () : (in x (Box (&mut p V)))
              g.b)]
          (let
            [_b (in-arena h.ar (box 1))]
            (match (& (deref (deref g.b)))
              [(A s)
                (begin
                  (close (deref (f)))
                  (deref s.n))]
              [_ 90]))))]
    (outer)))

(define (param-hold-lambda [h : (Hold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Hold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-tuple-lambda
  [h : (Tuple (& b (arena.Arena r)) i64)]
  [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Tuple (& b (arena.Arena r)) i64)]
                [q : (& r (G p))]) : (in r (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-enum-lambda [h : (EHold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (EHold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-array-lambda
  [h : (Array (& b (arena.Arena r)) 1)]
  [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Array (& b (arena.Arena r)) 1)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-box-lambda [h : (Box (& b (arena.Arena r)))] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Box (& b (arena.Arena r)))] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-ref-hold-lambda [h : (& c (Hold b r))] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (& c (Hold b r))] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-nested-carrier-lambda [h : (Outer b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Outer b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-generic-carrier-lambda [h : (GenHold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (GenHold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                q.b)
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-hold-lambda-return [h : (Hold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Hold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                (return q.b))
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-hold-lambda-if
  [h : (Hold b r)]
  [g : (& r (G p))]
  [v : (&mut p V)]
  [c : bool]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([h2 : (Hold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                (if c
                  q.b
                  (in-arena h2.ar (box v))))
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-hold-lambda-view-call [h : (Hold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Hold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                (view q))
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (param-hold-nested-lambda [h : (Hold b r)] [g : (& r (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close
          (deref
            ((lambda ([_h : (Hold b r)] [q : (& r (G p))]) : (in
                  r
                  (Box (&mut p V)))
                ((lambda () : (in r (Box (&mut p V)))
                    q.b)))
              h
              g)))
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  0)