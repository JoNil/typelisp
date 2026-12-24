;; #12730: writes and reads that need a name first, which main refused too: through
;; an unnamed view of a box, and through an arena's handle that a form gives. Each
;; function from `name-written` on but `main` has one error.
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

;; 6. A name pattern on what an unnamed view of a box holds: not supported.
(define (name-written [g : (&mut x GB)]) : unit
  (match (deref
    (let
      [z g.b]
      z))
    [m (set! m.v (new))]))

(define (name-written-name [g : (&mut x GB)]) : unit
  (let
    [n g.b]
    (match (deref
      (begin
        (skip)
        n))
      [m (set! m.v (new))])))

;; 7. A write through an arena's handle that a call or another form gives: not
;; supported.
(define (given-call [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (set! (deref (same o h)) (new)))

(define (given-call-lent [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (put (&mut (deref (same o h)))))

(define (given-call-field [o : (& (arena.Arena p))] [h : (in p (&mut p K))]) : unit
  (set! (deref (same-k o h)).b (box (new))))

(define (given-let [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (set!
    (deref
      (let
        [z h]
        z))
    (new)))

(define (given-begin-replaced [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (let
    [_old
      (replace!
        (deref
          (begin
            (skip)
            h))
        (new))]
    unit))

(define (given-call-read [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (value (& (deref (same o h)))))

(define (main) : i64
  0)