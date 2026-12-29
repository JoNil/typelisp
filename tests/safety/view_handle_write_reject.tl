;; #12842: an arena handle `(in p (&mut p V))` is written as a plain `&mut` is,
;; wherever it sits, a `match` binder, a tuple or a box: not under a borrow of what
;; it points to, nor through a `&`.
;; Each function but `main` has one error.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defenum E
  (:lifetimes p)
  (Y (in p (&mut p V)))
  (N))

(defstruct G
  (:lifetimes p)
  (e (E p))
  (n i64))

(define (new) : V
  (V.B 4096 1))

(define (lend [v : (&mut V)]) : unit
  (set! (deref v) (new)))

(define (lent [_a : (& (arena.Arena p))] [g : (&mut x (G p))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k))
        [(A s)
          (let
            [q (& s.n)]
            (match g.e
              [(Y m) (lend (&mut (deref m)))]
              [(N) unit])
            (deref (deref q)))]
        [_ 0])]
    [(N) 0]))

(define (replaced [_a : (& (arena.Arena p))] [g : (&mut x (G p))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k))
        [(A s)
          (let
            [q (& s.n)]
            (match g.e
              [(Y m)
                (let
                  [_o (replace! (deref m) (new))]
                  unit)]
              [(N) unit])
            (deref (deref q)))]
        [_ 0])]
    [(N) 0]))

(define (assigned [_a : (& (arena.Arena p))] [g : (&mut x (G p))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k))
        [(A s)
          (let
            [q (& s.n)]
            (match g.e
              [(Y m) (set! (deref m) (new))]
              [(N) unit])
            (deref (deref q)))]
        [_ 0])]
    [(N) 0]))

(define (shared [_a : (& (arena.Arena p))] [g : (& x (G p))]) : unit
  (match g.e
    [(Y m) (lend (&mut (deref m)))]
    [(N) unit]))

(define (in-tuple [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (tuple h 1)]
    (match (& (deref (tuple-ref t 0)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (tuple-ref t 0)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (in-tuples [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (tuple (tuple h 1) 1)]
    (match (& (deref (tuple-ref (tuple-ref t 0) 0)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (tuple-ref (tuple-ref t 0) 0)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (in-box [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (box h)]
    (match (& (deref (deref t)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (deref t)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (in-box-tuple [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (box (tuple h 1))]
    (match (& (deref (tuple-ref (deref t) 0)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (tuple-ref (deref t) 0)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (in-arena-tuple [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (in-arena _a (tuple h 1))]
    (match (& (deref (tuple-ref t 0)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (tuple-ref t 0)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (in-arena-box [_a : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [t (in-arena _a (box h))]
    (match (& (deref (deref t)))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set! (deref (deref t)) (new))
            (deref (deref q))))]
      [_ 0])))

(define (main) : i64
  0)