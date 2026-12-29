;; A view of borrowed storage is no value of its own, whatever form it comes
;; through (SPEC 3.9). Each function but `main` has one error: it takes a view
;; by value or writes behind a shared reference. All were accepted, and most
;; crashed. The issue is in the name of the row in view-positions.manifest;
;; view_positions.tl has the valid neighbours.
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

(defstruct I
  (k K)
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct G
  (i I)
  (k K)
  (e E)
  (t (Tuple K i64))
  (p (Box K))
  (o (Box K))
  (n i64))

(defstruct R
  (:lifetimes p)
  (g (& p i64))
  (v V))

(defenum ER
  (:lifetimes p)
  (YR (R p))
  (NR))

(defenum EB
  (:lifetimes p)
  (YB (Box (R p)))
  (NB))

(defstruct GR
  (:lifetimes p)
  (e (ER p))
  (b (EB p)))

(define (new) : V
  (V.B 1 1))

(define (mk) : K
  (K (box (new)) (new)))

(define (fresh [g : (& p i64)]) : (R p)
  (R g (new)))

(define (close [k : K]) : unit
  (set! (deref k.b) (new)))

(define (close-r [_r : (R p)]) : unit
  unit)

(define (spoil [b : (Box V)]) : unit
  (set! (deref b) (new)))

(define (lend [k : (&mut K)]) : unit
  (set! k.v (new)))

(define (view [i : (& r I)]) : (in r K)
  i.k)

(defdispatch chosen (scalar view))

(define (copy-under-write [g : (&mut q G)]) : i64
  (match g.e
    [(Y p)
      (let
        [t p]
        (match (& t.v)
          [(A z)
            (begin
              (set! p.v (new))
              (deref z.n))]
          [(B _ _) 1]))]
    [(N) 0]))

(define (shared-payload [_a : (& (arena.Arena x))] [g : (& x (GR x))]) : unit
  (match g.b
    [(YB p) (set! (deref p).v (new))]
    [(NB) unit]))

(define (payload-under-borrow [_a : (& (arena.Arena x))] [g : (&mut x (GR x))]) : i64
  (match (& g.b)
    [(YB s)
      (match g.b
        [(YB t)
          (match (& s.v)
            [(A z)
              (begin
                (set! (deref t).v (new))
                (deref z.n))]
            [(B _ _) 1])]
        [(NB) 2])]
    [(NB) 0]))

(define (call-part [_a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (let
    [y (view (& g.i))]
    (spoil y.b)))

(define (call-part-bound [_a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (let
    [y (chosen (& g.i))]
    [q y.b]
    (set! (deref q) (new))))

(define (call-part-replaced [_a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (let
    [y (view (& g.i))]
    [t (box (new))]
    [_o (replace! t y.b)]
    unit))

(define (call-with [g : (& q G)]) : unit
  (with ([_k (view (& g.i)) close]) unit))

(define (call-lent [g : (& q G)]) : unit
  (lend (&mut (view (& g.i)))))

(define (begin-lent [g : (& q G)]) : unit
  (lend
    (&mut
      (begin
        (close (mk))
        (tuple-ref g.t 0)))))

(define (if-part [_a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (let
    [y
      (if (> g.n 0)
        g.i.k
        g.k)]
    (spoil y.b)))

(define (arena-part [a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (let
    [y (in-arena a g.i.k)]
    (spoil y.b)))

(define (copy-part [_a : (& (arena.Arena x))] [g : (& x G)]) : unit
  (match g.i
    [(I p _)
      (let
        [q p]
        (spoil q.b))]))

(define (deref-cond [g : (& q G)]) : unit
  (close (deref (cond [(> g.n 0) g.p] [else g.o]))))

(define (deref-fresh-join [g : (& q G)]) : unit
  (close
    (deref
      (box
        (if (> g.n 0)
          g.i.k
          (mk))))))

(define (with-element [g : (& q G)]) : unit
  (with ([_k (tuple-ref g.t 0) close]) unit))

(define (with-box-contents [_a : (& (arena.Arena x))] [g : (& x (GR x))]) : unit
  (match g.b
    [(YB p) (with ([_r (deref p) close-r]) unit)]
    [(NB) unit]))

(define (main) : i64
  0)