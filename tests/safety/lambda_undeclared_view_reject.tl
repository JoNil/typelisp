;; #12873: a lambda's declared result must name the view its body gives. A
;; captured, passed or called view that holds references is no owned result, in
;; or outside an arena, and no view of another lifetime.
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

(defstruct W
  (:lifetimes p)
  (w (Box (&mut p V)))
  (n i64))

(defenum M
  (:lifetimes p)
  (Y (Box (&mut p V)))
  (N))

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (view [g : (& x (G p))]) : (in x (Box (&mut p V)))
  g.b)

(define (run [f : (-> (& w (G p)) (Box (&mut p V)))] [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (close (deref (f g)))
        (deref s.n))]
    [_ 90]))

(define (issue [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (close
            (deref
              ((lambda () : (Box (&mut p V))
                  g.b)))))
        (deref s.n))]
    [_ 90]))

(define (capture [g : (& x (G p))]) : i64
  (let
    [_f
      (lambda () : (Box (&mut p V))
        g.b)]
    1))

(define (in-arena-capture [a : (& (arena.Arena r))] [g : (& x (G p))]) : i64
  (in-arena
    a
    (begin
      (close
        (deref
          ((lambda () : (Box (&mut p V))
              g.b))))
      1)))

(define (with-escape-capture [g : (& x (G p))]) : i64
  (let
    [a (arena.make)]
    (with-escape
      a
      (begin
        (close
          (deref
            ((lambda () : (Box (&mut p V))
                g.b))))
        1))))

(define (parameter [_g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (& w (G p))]) : (Box (&mut p V))
          q.b)]
      1)))

(define (called [g : (& x (G p))]) : i64
  (let
    [_f
      (lambda () : (Box (&mut p V))
        (view g))]
    1))

(define (called-begin [g : (& x (G p))]) : i64
  (let
    [_f
      (lambda ([n : i64]) : (Box (&mut p V))
        (begin
          n
          (view g)))]
    1))

(define (joined [g : (& x (G p))] [c : bool]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([m : (&mut p V)]) : (Box (&mut p V))
          (if c
            g.b
            (box m)))]
      1)))

(define (returned [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut p V))
          (return g.b))]
      1)))

(define (nested [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut p V))
          ((lambda () : (Box (&mut p V))
              g.b)))]
      1)))

(define (nested-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut p V))
          ((lambda () : (in x (Box (&mut p V)))
              g.b)))]
      1)))

(define (callback [g : (& x (G p))]) : i64
  (run
    (lambda ([q : (& w (G p))]) : (Box (&mut p V))
      (view q))
    g))

(define (callback-begin [g : (& x (G p))]) : i64
  (run
    (lambda ([q : (& w (G p))]) : (Box (&mut p V))
      (begin
        (view q)))
    g))

(define (tuple-field [g : (& x (G p))]) : i64
  (let
    [_f
      (lambda () : (Tuple (Box (&mut p V)) i64)
        (tuple g.b 1))]
    1))

(define (struct-field [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (W p)
          (W g.b 1))]
      1)))

(define (enum-payload [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (M p)
          (M.Y g.b))]
      1)))

(define (whole-struct [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (G p)
          (deref g))]
      1)))

(define (one-lifetime [g : (& x (G x))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut x V))
          g.b)]
      1)))

(define (other-view [g : (& x (G p))] [_h : (& y i64)]) : i64
  (let
    [_f
      (lambda () : (in y (Box (&mut p V)))
        g.b)]
    1))

(define (other-view-parameter [_g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (& y (G p))]) : (in x (Box (&mut p V)))
          q.b)]
      1)))

(define (undeclared [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ()
          g.b)]
      1)))

(define (mixed-brand-param-uncalled
  [_o : (& (arena.Arena r))]
  [_g : (& r (G p))]) : i64
  (let
    [_f
      (lambda ([q : (in r (Box (&mut p V)))]) : (Box (&mut p V))
        q)]
    1))

(define (mixed-brand-param-local-uncalled
  [_o : (& (arena.Arena r))]
  [_g : (& r (G p))]) : i64
  (let
    [_f
      (lambda ([q : (in r (Box (&mut p V)))]) : (Box (&mut p V))
        (let
          [q2 q]
          q2))]
    1))

(define (mixed-brand-param-if
  [_o : (& (arena.Arena r))]
  [_g : (& r (G p))]
  [c : bool]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (in r (Box (&mut p V)))] [m : (&mut p V)]) : (Box
            (&mut p V))
          (if c
            q
            (box m)))]
      1)))

(define (mixed-brand-param-if-else
  [_o : (& (arena.Arena r))]
  [_g : (& r (G p))]
  [c : bool]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (in r (Box (&mut p V)))] [m : (&mut p V)]) : (Box
            (&mut p V))
          (if c
            (box m)
            q))]
      1)))

(define (mixed-brand-param-match
  [_o : (& (arena.Arena r))]
  [_g : (& r (G p))]
  [c : bool]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (in r (Box (&mut p V)))] [m : (&mut p V)]) : (Box
            (&mut p V))
          (match c
            [true q]
            [false (box m)]))]
      1)))

(define (mixed-brand-param-return [_o : (& (arena.Arena r))] [_g : (& r (G p))]) : i64
  (let
    [_f
      (lambda ([q : (in r (Box (&mut p V)))]) : (Box (&mut p V))
        (return q))]
    1))

(define (with-arena-shadowed-param [_g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([q : (& z (G p))]) : (Box (&mut p V))
          (view q))]
      1)))

(define (main) : i64
  0)