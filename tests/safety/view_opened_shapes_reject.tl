;; #12730: the unsafe neighbours of the forms in
;; tests/integration/view_opened_shapes.tl: a borrow that is still live, also through
;; another name, a handle or a view used after its arena, a value used after it
;; moved. Each function from `match-written` on but `main` has one error.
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

;; 1. A `match` on a `let` that has no name, or another form that gives a view:
;; what it binds is read-only. view_opened_shapes.tl has the ways to write it.
(define (match-written [g : (&mut x G)]) : unit
  (match (let
    [z g.e]
    z)
    [(Y m) (set! m.v (new))]
    [(N) unit]))

(define (match-reference-written [g : (&mut x (GM p))]) : unit
  (match (let
    [z g.e]
    z)
    [(YM m) (set! (deref m) (new))]
    [(NM) unit]))

(define (match-reference-moved [g : (&mut x (GM p))]) : unit
  (match (let
    [z g.e]
    z)
    [(YM m) (put m)]
    [(NM) unit]))

(define (match-name-let [g : (&mut x G)]) : i64
  (let
    [n g.e]
    (match n
      [(Y l)
        (match (& l.v)
          [(A s)
            (begin
              (match (let
                [z n]
                z)
                [(Y m) (set! m.v (new))]
                [(N) unit])
              (deref s.n))]
          [_ 0])]
      [(N) 0])))

(define (match-name-begin [g : (&mut x G)]) : i64
  (let
    [n g.e]
    (match n
      [(Y l)
        (match (& l.v)
          [(A s)
            (begin
              (match (begin
                (skip)
                n)
                [(Y m) (set! m.v (new))]
                [(N) unit])
              (deref s.n))]
          [_ 0])]
      [(N) 0])))

(define (match-name-with [g : (&mut x G)]) : i64
  (let
    [n g.e]
    (match n
      [(Y l)
        (match (& l.v)
          [(A s)
            (begin
              (match (with ([_k 1 close]) n)
                [(Y m) (set! m.v (new))]
                [(N) unit])
              (deref s.n))]
          [_ 0])]
      [(N) 0])))

(define (match-name-path [g : (&mut x G)]) : i64
  (let
    [n g.e]
    (match g.e
      [(Y l)
        (match (& l.v)
          [(A s)
            (begin
              (match (let
                [z n]
                z)
                [(Y m) (set! m.v (new))]
                [(N) unit])
              (deref s.n))]
          [_ 0])]
      [(N) 0])))

(define (match-second-name [g : (&mut x G)]) : i64
  (let
    [o g.e]
    [n o]
    (match o
      [(Y l)
        (match (& l.v)
          [(A s)
            (begin
              (match (let
                [z n]
                z)
                [(Y m) (set! m.v (new))]
                [(N) unit])
              (deref s.n))]
          [_ 0])]
      [(N) 0])))

(define (match-join [g : (&mut x (GF p))] [c : bool]) : unit
  (match g.f
    [(YF b)
      (match (if c
        b
        b)
        [(YM m) (set! (deref m) (new))]
        [(NM) unit])]
    [(NF) unit]))

(define (match-binder-let [g : (&mut x (GF p))]) : i64
  (match g.f
    [(YF a)
      (match a
        [(YM l)
          (match (& (deref l))
            [(A s)
              (begin
                (match g.f
                  [(YF b)
                    (match (let
                      [z b]
                      z)
                      [(YM m) (set! (deref m) (new))]
                      [(NM) unit])]
                  [(NF) unit])
                (deref s.n))]
            [_ 0])]
        [(NM) 0])]
    [(NF) 0]))

(define (match-binder-begin [g : (&mut x (GF p))]) : i64
  (match g.f
    [(YF a)
      (match a
        [(YM l)
          (match (& (deref l))
            [(A s)
              (begin
                (match (begin
                  (skip)
                  a)
                  [(YM m) (set! (deref m) (new))]
                  [(NM) unit])
                (deref s.n))]
            [_ 0])]
        [(NM) 0])]
    [(NF) 0]))

(define (match-part-taken [g : (&mut x G)]) : unit
  (match (let
    [z g.e]
    z)
    [(Y m) (take-box m.b)]
    [(N) unit]))

;; 2. A captured arena handle, which a second call of the closure can meet again
;; where the first one stored it: no `set!` through one in a tuple or box, and one
;; that is used as a place is not boxed or given to a call.
(define (captured-tuple-set [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (let
    [t (tuple h 1)]
    ((lambda () : unit
        (set! (deref (tuple-ref t 0)) (new))))))

(define (captured-box-set [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  (let
    [t (box h)]
    ((lambda () : unit
        (set! (deref (deref t)) (new))))))

(define (captured-set-twice
  [o : (& (arena.Arena p))]
  [h : (in p (&mut p V))]
  [z : (&mut q (Z p))]) : i64
  (let
    [t (tuple h 1)]
    (let
      [w
        (lambda () : i64
          (let
            [r
              (match (& (deref z.r))
                [(A s)
                  (begin
                    (set! (deref (tuple-ref t 0)) (new))
                    (deref s.n))]
                [_ 0])]
            (begin
              (set! z.r (&mut (deref (tuple-ref t 0))))
              r)))]
      (begin
        (w)
        (w)))))

(define (captured-boxed [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : unit
  ((lambda () : unit
      (begin
        (set! (deref h) (new))
        (let
          [y (box h)]
          (set! (deref (deref y)) (new)))))))

(define (captured-given-twice
  [o : (& (arena.Arena p))]
  [h : (in p (&mut p V))]
  [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : i64
        (let
          [r
            (match (& (deref z.r))
              [(A s)
                (begin
                  (set! (deref h) (new))
                  (deref s.n))]
              [_ 0])]
          (begin
            (set! z.r (same o h))
            r)))]
    (begin
      (w)
      (w))))

;; 3. A write into a box that an enum in an arena holds, when the contents hold a
;; reference: not supported yet. view_owned_rewrites_ok.tl has the way to write.
(define (arena-box-written [_o : (& (arena.Arena p))] [a : (in p (EB p))]) : unit
  (match a
    [(YB k) (set! (deref k).v (new))]
    [(NB) unit]))

(define (arena-box-lent [_o : (& (arena.Arena p))] [a : (in p (EB p))]) : unit
  (match a
    [(YB k) (put (&mut (deref k).v))]
    [(NB) unit]))

(define (arena-box-replaced [_o : (& (arena.Arena p))] [a : (in p (EB p))]) : unit
  (match a
    [(YB k)
      (let
        [_old (replace! (deref k).v (new))]
        unit)]
    [(NB) unit]))

;; 4. A view that a statement reads and drops.
(define (dropped-moved) : i64
  (let
    [g (make-g)]
    (begin
      (take g.e)
      (let
        [r (& g)]
        (begin
          r.e
          1)))))

(define (dropped-live) : unit
  (let
    [a (arena.make)]
    [g (in-arena (& a) (box (make-g)))]
    [w (&mut (deref g).e)]
    [r (& (deref g))]
    (begin
      r.e
      (set! (deref w) E.N))))

(define (dropped-arena-ended) : i64
  (let
    [a (arena.make)]
    [g (in-arena (& a) (box (make-g)))]
    [r (& (deref g))]
    (begin
      (arena.destroy-safe! a)
      r.e
      1)))

(define (dropped-taken) : i64
  (let
    [a (arena.make)]
    [g (in-arena (& a) (box (make-g)))]
    [r (& (deref g))]
    (begin
      (take
        (begin
          r.n
          r.e))
      1)))

;; 5. A part of an arena's value that holds references, taken without a name.
(define (part-live [o : (& (arena.Arena p))] [x : (in p (R p))]) : i64
  (let
    [_k 1]
    (match (& (deref x.b))
      [(A s)
        (let
          [y
            (in-arena
              o
              (box
                (begin
                  (skip)
                  x).b))]
          (begin
            (set! (deref (deref y)) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-live-let [o : (& (arena.Arena p))] [x : (in p (R p))]) : i64
  (let
    [_k 1]
    (match (& (deref x.b))
      [(A s)
        (let
          [y
            (in-arena
              o
              (box
                (let
                  [z x]
                  z).b))]
          (begin
            (set! (deref (deref y)) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-live-call [o : (& (arena.Arena p))] [x : (in p (R p))]) : i64
  (let
    [_k 1]
    (match (& (deref x.b))
      [(A s)
        (let
          [y (in-arena o (box (same-r o x).b))]
          (begin
            (set! (deref (deref y)) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-live-tuple [o : (& (arena.Arena p))] [x : (in p (R p))]) : i64
  (let
    [_k 1]
    (match (& (deref x.b))
      [(A s)
        (let
          [y
            (in-arena
              o
              (tuple
                (begin
                  (skip)
                  x).b
                1))]
          (begin
            (set! (deref (tuple-ref y 0)) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-live-raw [o : (& (arena.Arena p))] [x : (in p (R p))]) : i64
  (let
    [_k 1]
    (match (& (deref x.b))
      [(A s)
        (let
          [y
            (in-arena
              o
              (begin
                (skip)
                x).b)]
          (begin
            (set! (deref y) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-live-local [i : (& q i64)]) : i64
  (let
    [a (arena.make)]
    [x (in-arena (& a) (make-r i))]
    (match (& (deref x.b))
      [(A s)
        (let
          [y
            (in-arena
              (& a)
              (box
                (begin
                  (skip)
                  x).b))]
          (begin
            (set! (deref (deref y)) (new))
            (deref s.n)))]
      [_ 90])))

(define (part-of-view [a : (& (arena.Arena x))] [r : (& q (R z))]) : i64
  (let
    [w (in-arena a (box (deref r).v))]
    (value (& (deref w)))))

(define (main) : i64
  0)