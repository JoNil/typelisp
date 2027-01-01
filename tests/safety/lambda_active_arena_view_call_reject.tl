;; #12873: calling a closure whose result names a free borrowed view tag inside
;; an active arena (`with-arena` or `in-arena`) must keep its result as a view
;; instead of consuming the prepended active-arena tag as proof of ownership.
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

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (with-arena-call [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (close
            (deref
              ((lambda () : (in x (Box (&mut p V)))
                  g.b)))))
        (deref s.n))]
    [_ 90]))

(define (in-arena-call [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (let
          [o (arena.make)]
          (in-arena
            o
            (close
              (deref
                ((lambda () : (in x (Box (&mut p V)))
                    g.b))))))
        (deref s.n))]
    [_ 90]))

(define (in-arena-param-call [o : (& (arena.Arena r))] [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (in-arena
          o
          (close
            (deref
              ((lambda () : (in x (Box (&mut p V)))
                  g.b)))))
        (deref s.n))]
    [_ 90]))

(define (with-arena-multi-tag-call [_o : (& (arena.Arena r))] [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (close
            (deref
              ((lambda () : (in r (in x (Box (&mut p V))))
                  g.b)))))
        (deref s.n))]
    [_ 90]))

(defstruct Wrap
  (:lifetimes r p)
  (f (-> (& r (G p)) (in r (Box (&mut p V))))))

(define (with-arena-wrapped-view-call [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (let
            [w
              (Wrap
                (lambda ([q : (& x (G p))]) : (in x (Box (&mut p V)))
                  q.b))]
            (close (deref (w.f g)))))
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  (let
    [o (arena.make)]
    [v (V.A (S (box 7) 1))]
    [g (G (box (&mut v)) 1)]
    (+
      (with-arena-call (& g))
      (+
        (in-arena-call (& g))
        (+
          (in-arena-param-call (& o) (& g))
          (+
            (with-arena-multi-tag-call (& o) (& g))
            (with-arena-wrapped-view-call (& g))))))))