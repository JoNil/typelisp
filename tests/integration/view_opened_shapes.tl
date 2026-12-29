;; #12730: forms that the marks for views made possible. A write reaches the
;; owner, which is read back after each one, and nothing is dropped twice. Their
;; unsafe neighbours are in tests/safety/view_opened_shapes_reject.tl.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (old) : V
  (V.A (S (box 7) 1)))

(define (new [n : i64]) : V
  (V.B n 1))

(define (value [v : (& V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B q _) q]))

(define (put [v : (&mut V)] [n : i64]) : unit
  (set! (deref v) (new n)))

(define (skip [_n : i64]) : unit
  unit)

;; 1. A `match` on a `let` of an enum's view that has no name is read-only. These
;; are the ways to write: the view gets a name first, or the place is matched.
(defstruct K
  (v V)
  (b (Box V)))

(defstruct M
  (:lifetimes p)
  (m (&mut p V))
  (n i64))

(defenum E
  (Y K)
  (N))

(defenum EM
  (:lifetimes p)
  (YM (M p))
  (NM))

(defstruct G
  (e E)
  (o E)
  (n i64))

(defstruct GM
  (:lifetimes p)
  (e (EM p))
  (n i64))

(define (matched [g : (&mut x G)] [how : i64]) : unit
  (let
    [z g.e]
    (match z
      [(Y k)
        (cond
          [(= how 1) (set! k.v (new 11))]
          [(= how 2) (put (&mut k.v) 12)]
          [(= how 3)
            (let
              [old (replace! k.v (new 13))]
              (put (&mut k.v) (+ 100 (value (& old)))))]
          [(= how 4) (set! (deref k.b) (new 14))]
          [else
            (let
              [old (replace! k.b (box (new 15)))]
              (set! (deref old) (new 999)))])]
      [(N) unit])))

(define (score [e : (& E)]) : i64
  (match e
    [(Y k) (+ (* 1000 (value (& k.v))) (value (& (deref k.b))))]
    [(N) -1]))

(define (matched-reference [g : (&mut x (GM p))] [n : i64]) : unit
  (match g.e
    [(YM h) (set! (deref h.m) (new n))]
    [(NM) unit]))

(define (shape-match) : i64
  (let
    [k1 (K (old) (box (old)))]
    [k2 (K (old) (box (old)))]
    [g (G (E.Y k1) (E.Y k2) 1)]
    [v (old)]
    (cond
      [(!=
          (begin
            (matched (&mut g) 1)
            (score (& g.e)))
          11007)
        1]
      [(!=
          (begin
            (matched (&mut g) 2)
            (score (& g.e)))
          12007)
        2]
      [(!=
          (begin
            (matched (&mut g) 3)
            (score (& g.e)))
          112007)
        3]
      [(!=
          (begin
            (matched (&mut g) 4)
            (score (& g.e)))
          112014)
        4]
      [(!=
          (begin
            (matched (&mut g) 5)
            (score (& g.e)))
          112015)
        5]
      [(!= (score (& g.o)) 7007) 6]
      [(!=
          (begin
            (let
              [h (GM (EM.YM (M (&mut v) 1)) 1)]
              (matched-reference (&mut h) 16))
            (value (& v)))
          16)
        7]
      [else 0])))

;; 2. A view that a statement reads and drops.
(defenum Outer
  (In E)
  (Out))

(defstruct H
  (v E)
  (e Outer)
  (o (Box E))
  (a (Array E 2))
  (t (Tuple E i64))
  (n i64))

(define (make-e [n : i64]) : E
  (E.Y (K (new n) (box (new n)))))

(define (dropped [how : i64]) : i64
  (let
    [a (arena.make)]
    [h
      (in-arena
        (& a)
        (box
          (H
            (make-e 1)
            (Outer.In (make-e 2))
            (box (make-e 3))
            (array (make-e 4) (make-e 5))
            (tuple (make-e 6) 1)
            1)))]
    (begin
      (let
        [g (& (deref h))]
        (cond
          [(= how 1)
            (begin
              ;; lint-allow: no-effect -- the dropped view is what is tested.
              g.v
              unit)]
          [(= how 2)
            (begin
              (if (> g.n 0)
                g.v
                (begin
                  (skip 1)
                  g.v))
              unit)]
          [(= how 3)
            (begin
              (begin
                ;; lint-allow: no-effect -- the dropped value is what is tested.
                g.n
                g.v)
              unit)]
          [(= how 4)
            (begin
              (deref g.o)
              unit)]
          [(= how 5)
            (begin
              (match g.e
                [(In p) p]
                [(Out) (return 0)])
              unit)]
          [(= how 6)
            (begin
              (match g.e
                [(In p)
                  (let
                    [q p]
                    q)]
                [(Out) (return 0)])
              unit)]
          [(= how 7)
            (begin
              ;; lint-allow: unused-unsafe -- the form that gives the view is what is tested.
              (unsafe
                g.v)
              unit)]
          [(= how 8)
            (begin
              (in-arena (& a) g.v)
              unit)]
          [(= how 9)
            (begin
              (with-arena s g.v)
              unit)]
          [(= how 10)
            (begin
              (match g.o
                [(box k) k])
              unit)]
          [(= how 11)
            (begin
              (match g.t
                [(tuple k _) k])
              unit)]
          [(= how 12)
            (begin
              (match g.a
                [(array k _) k])
              unit)]
          [else unit]))
      ;; The owner has all its values, and is written again.
      (let
        [sum
          (+
            (score (& (deref h).v))
            (+
              (match (& (deref h).e)
                [(In e) (score e)]
                [(Out) 0])
              (+
                (score (& (deref (deref h).o)))
                (+
                  (score (& (array-ref (deref h).a 0)))
                  (+
                    (score (& (array-ref (deref h).a 1)))
                    (score (& (tuple-ref (deref h).t 0))))))))]
        (begin
          (set! (deref h).v (make-e 9))
          (+ sum (score (& (deref h).v))))))))

(define (shape-dropped) : i64
  (let
    [wrong : i64 0]
    [how : i64 0]
    (begin
      (while (< how 13)
        (when (!= (dropped how) 30030) (set! wrong (+ how 1)))
        (set! how (+ how 1)))
      wrong)))

(define (main) : i64
  (cond [(!= (shape-match) 0) 1] [(!= (shape-dropped) 0) 2] [else 42]))