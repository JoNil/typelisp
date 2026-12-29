;; #12873: a lambda declared to return an owned value must not return a
;; captured view, and a view-returning closure or indirect call stays a view
;; inside `with-arena`, `in-arena`, and `with-escape`.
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

(define (repro-with-arena [g : (& x (G p))]) : i64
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

(define (let-with-arena [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [f
        (lambda () : (Box (&mut p V))
          g.b)]
      (begin
        (close (deref (f)))
        1))))

(define (unused-with-arena [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut p V))
          g.b)]
      1)))

(define (unused-outside [g : (& x (G p))]) : i64
  (let
    [_f
      (lambda () : (Box (&mut p V))
        g.b)]
    1))

(define (begin-with-arena [g : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut p V))
          (begin
            g.b))]
      1)))

(define (if-with-arena [g : (& x (G p))] [g2 : (& x (G p))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda ([n : i64]) : (Box (&mut p V))
          (if (= n 1)
            g.b
            g2.b))]
      1)))

(define (in-arena-call [a : (& (arena.Arena r))] [g : (& x (G p))]) : i64
  (in-arena
    a
    (begin
      (close
        (deref
          ((lambda () : (Box (&mut p V))
              g.b))))
      1)))

(define (with-escape-call [g : (& x (G p))]) : i64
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

(define (nested-owned [g : (& x (G p))]) : i64
  (with-arena
    z
    (begin
      (close
        (deref
          ((lambda () : (Box (&mut p V))
              ((lambda () : (Box (&mut p V))
                  g.b))))))
      1)))

(define (nested-view-to-owned [g : (& x (G p))]) : i64
  (with-arena
    z
    (begin
      (close
        (deref
          ((lambda () : (Box (&mut p V))
              ((lambda () : (in x (Box (&mut p V)))
                  g.b))))))
      1)))

(define (explicit-view-mut [g : (& x (G p))]) : i64
  (with-arena
    z
    (begin
      (close
        (deref
          ((lambda () : (in x (Box (&mut p V)))
              g.b))))
      1)))

(define (indirect-view-mut [f : (-> (in x (Box (&mut p V))))]) : i64
  (with-arena
    z
    (begin
      (close (deref (f)))
      1)))

(define (explicit-return [g : (& x (G p))]) : i64
  (with-arena
    z
    (begin
      (close
        (deref
          ((lambda () : (Box (&mut p V))
              (return g.b)))))
      1)))

(define (same-lifetime-with-arena [g : (& x (G x))]) : i64
  (with-arena
    z
    (let
      [_f
        (lambda () : (Box (&mut x V))
          g.b)]
      1)))

(define (same-lifetime-fn-type [g : (& x (G x))]) : i64
  (let
    [f : (-> (Box (&mut x V)))
      (lambda () : (Box (&mut x V))
        g.b)]
    (let
      [_r (f)]
      1)))

(define (same-lifetime-explicit-view-mut [g : (& x (G x))]) : i64
  (with-arena
    z
    (begin
      (close
        (deref
          ((lambda () : (in x (Box (&mut x V)))
              g.b))))
      1)))

(define (main) : i64
  0)