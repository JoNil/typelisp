;; #12730: what leaves the forms in tests/integration/view_opened_shapes.tl
;; does not outlive what it points to. Each function from `dropped-named` on but
;; `main` has one error.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct K
  (b (Box V))
  (v V))

(defenum E
  (Y K)
  (N))

(defstruct G
  (e E)
  (n i64))

(define (new) : V
  (V.B 100 1))

(define (make-g) : G
  (G (E.Y (K (box (new)) (new))) 1))

(define (value [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(defenum EM
  (:lifetimes p)
  (YM (&mut p V))
  (NM))

(defstruct GM
  (:lifetimes p)
  (e (EM p))
  (n i64))

(defenum F
  (:lifetimes p)
  (YF (EM p))
  (NF))

(defstruct GF
  (:lifetimes p)
  (f (F p))
  (n i64))

(defstruct GB
  (b (Box K))
  (n i64))

(defenum EH
  (:lifetimes p)
  (YH (in p (&mut p V)))
  (NH))

(defstruct GH
  (:lifetimes p)
  (e (EH p))
  (n i64))

(define (make-k) : K
  (K (box (new)) (new)))

(define (skip) : unit
  unit)

(define (close [_n : i64]) : unit
  unit)

(define (put [v : (&mut V)]) : unit
  (set! (deref v) (new)))

(define (take-k [_k : K]) : unit
  unit)

(define (take [_e : E]) : unit
  unit)

(define (take-box [_b : (Box V)]) : unit
  unit)

(define (handle [a : (& (arena.Arena r))]) : (in r (&mut r V))
  (let
    [b (in-arena a (box (new)))]
    (&mut (deref b))))

(define (same [_a : (& (arena.Arena r))] [h : (in r (&mut r V))]) : (in
    r
    (&mut r V))
  h)

(define (give [_a : (& (arena.Arena r))] [h : (in r (&mut r V))]) : unit
  (set! (deref h) (new)))

(defstruct R
  (:lifetimes p)
  (r (& p i64))
  (v V)
  (b (Box V)))

(defenum EB
  (:lifetimes p)
  (YB (Box (R p)))
  (NB))

(define (make-r [i : (& p i64)]) : (R p)
  (R i (new) (box (new))))

(define (same-r [_a : (& (arena.Arena r))] [k : (in r (R r))]) : (in r (R r))
  k)

(define (same-k [_a : (& (arena.Arena r))] [h : (in r (&mut r K))]) : (in
    r
    (&mut r K))
  h)

(defstruct Z
  (:lifetimes p)
  (r (&mut p V)))

(defstruct Q
  (:lifetimes p)
  (r (& p i64))
  (v V))

(defstruct W
  (:lifetimes p)
  (q (Q p))
  (v V))

(define (make-w [i : (& p i64)]) : (W p)
  (W (Q i (new)) (new)))

;; 4. A view that a statement reads and drops.
(define (dropped-named) : i64
  (let
    [a (arena.make)]
    [g (in-arena (& a) (box (make-g)))]
    [r (& (deref g))]
    [y
      (if (> r.n 0)
        r.e
        (deref r).e)]
    (begin
      (take y)
      1)))

(define (main) : i64
  0)