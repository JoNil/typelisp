;; #12873: a borrowed view tag cannot satisfy an inner arena-only tag in a
;; lambda's declared result via outlives (`with-arena` or `in-arena`).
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

(define (with-arena-view [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (let
            [f : (-> (in z (Box (&mut p V))))
              (lambda () : (in z (Box (&mut p V)))
                g.b)]
            (close (deref (f)))))
        (deref s.n))]
    [_ 90]))

(define (in-arena-view [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (let
          [o (arena.make)]
          (in-arena
            o
            (let
              [f : (-> (in o (Box (&mut p V))))
                (lambda () : (in o (Box (&mut p V)))
                  g.b)]
              (close (deref (f))))))
        (deref s.n))]
    [_ 90]))

(define (with-arena-return-view [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (let
            [f : (-> (in z (Box (&mut p V))))
              (lambda () : (in z (Box (&mut p V)))
                (return g.b))]
            (close (deref (f)))))
        (deref s.n))]
    [_ 90]))

(define (with-arena-mixed-ref-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [b (box (cast 1 : i64))]
      [d (& (deref b))]
      [_f : (-> (in z (Box (&mut p V))))
        (lambda () : (in z (Box (&mut p V)))
          (begin
            d
            g.b))]
      1)))

(define (with-arena-mixed-ref-return-view [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [b (box (cast 1 : i64))]
      [d (& (deref b))]
      [_f : (-> (in z (Box (&mut p V))))
        (lambda () : (in z (Box (&mut p V)))
          (return
            (begin
              d
              g.b)))]
      1)))

(define (in-arena-mixed-ref-view [g : (& x (G p))]) : i64
  (let
    [o (arena.make)]
    (in-arena
      o
      (let
        [b (box (cast 1 : i64))]
        [d (& (deref b))]
        [_f : (-> (in o (Box (&mut p V))))
          (lambda () : (in o (Box (&mut p V)))
            (begin
              d
              g.b))]
        1))))

(define (main) : i64
  (let
    [v (V.A (S (box 7) 1))]
    [g (G (box (&mut v)) 1)]
    (+
      (with-arena-view (& g))
      (+
        (in-arena-view (& g))
        (+
          (with-arena-return-view (& g))
          (+
            (with-arena-mixed-ref-view (& g))
            (+
              (with-arena-mixed-ref-return-view (& g))
              (in-arena-mixed-ref-view (& g)))))))))