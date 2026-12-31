;; #13323: an unnamed array element `v[i]` may be any element, so what a `&mut`
;; or arena box in it refers to overlaps named elements of the same array, and a
;; borrow of a non-Copy element (or part holding the reference) conflicts with a
;; write through an unnamed element.
(import stdlib.arena)

(defstruct S
  (p (Box i64)))

(defenum V
  (Small i64)
  (Big S))

(defstruct Q
  (:lifetimes p)
  (b (&mut p V))
  (n i64))

(defstruct QQ
  (:lifetimes p)
  (q (Q p))
  (n i64))

(defstruct I
  (:lifetimes p)
  (c (&mut p V)))

(defstruct J
  (:lifetimes p q)
  (b (&mut q (I p))))

(defstruct JA
  (:lifetimes p q)
  (b (&mut q (Array (Q p) 2))))

(defstruct Held
  (:lifetimes t p)
  (e (& t (Q p))))

(defstruct HeldMut
  (:lifetimes t p)
  (e (&mut t (Q p))))

(define (read [r : (& V)]) : i64
  (match r
    [(V.Big s) (deref s.p)]
    [(V.Small n) n]))

(define (spoil [w : (&mut V)]) : i64
  (set! (deref w) (V.Small 1))
  0)

(define (spoil-held [h : (HeldMut t r)]) : unit
  (set! (deref (deref h.e).b) (V.Small 1)))

(define (referent [q : (& t (Q r))]) : (& t V)
  (& (deref (deref q).b)))

;; Issue #13323 repro: match on named element's `&mut`, overwrite via dynamic index.
(define (issue-repro [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    (match (& (deref (array-ref v 0).b))
      [(V.Big s)
        (begin
          (set! (deref (array-ref v i).b) (V.Small 1))
          (deref s.p))]
      [(V.Small k) k])))

(define (dynamic-then-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [_k (spoil (&mut (deref (array-ref v 0).b)))]
    (read z)))

(define (two-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [_k (spoil (&mut (deref (array-ref v (- 1 i)).b)))]
    (read z)))

(define (nested-crossed [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) i).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v i) 0).b)))]
    (read z)))

;; d6: array behind `&mut` in outer array with crossed named/dynamic indices.
(define (arr-behind-rev [v : (&mut (Array (JA r q) 2))] [i : i64]) : i64
  (let
    [z (& (deref (array-ref (deref (array-ref (deref v) i).b) 1).b))]
    (set! (deref (array-ref (deref (array-ref (deref v) 0).b) i).b) (V.Small 1))
    (read z)))

(define (behind-two-references
  [x : (&mut q (I r))]
  [y : (&mut q (I r))]
  [i : i64]) : i64
  (let
    [v : (Array (J r q) 2) (array (J x) (J y))]
    [z (& (deref (deref (array-ref v 0).b).c))]
    [_k (spoil (&mut (deref (deref (array-ref v i).b).c)))]
    (read z)))

(define (skip-store-only [v : (&mut (Array (Q r) 2))] [i : i64]) : unit
  (set!
    (deref (array-ref (deref v) 0).b)
    (match (& (deref (array-ref (deref v) 0).b))
      [(V.Big s)
        (begin
          (set! (deref (array-ref (deref v) i).b) (V.Small 1))
          (V.Small (deref s.p)))]
      [(V.Small n) (V.Small n)])))

(define (move-element [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [m (array-ref v 0)]
    (spoil m.b)
    (read z)))

(define (element-held [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read (referent q))))

(define (element-part [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (QQ r) 2) (array (QQ (Q x 1) 1) (QQ (Q y 2) 2))]
    [q (& (array-ref v 0).q)]
    (set! (deref (array-ref v i).q.b) (V.Small 1))
    (read (referent q))))

(define (element-stored [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [h (Held (& (array-ref v 0)))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read (referent h.e))))

(define (element-borrowed-by-loop [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 1) (array (Q x 1))]
    [w : (Q r) (Q y 2)]
    [z (referent (& w))]
    [t : i64 0]
    [k : i64 0]
    (while (< k 2)
      (set! (deref (array-ref v i).b) (V.Small 1))
      (+= t (read z))
      (set! z (referent (& (array-ref v 0))))
      (+= k 1))
    t))

(define (arena-box-literal-then-dynamic [a : (& (arena.Arena r))] [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (V.Big (S (box 42))))) 1)
        (tuple (in-arena a (box (V.Small 0))) 2))]
    [z (& (deref (tuple-ref (array-ref v 0) 0)))]
    [_k (spoil (&mut (deref (tuple-ref (array-ref v i) 0))))]
    (read z)))

(define (arena-box-mut-write
  [a : (& (arena.Arena ar))]
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (Q x 1))) 1)
        (tuple (in-arena a (box (Q y 2))) 2))]
    (match (& (deref (deref (tuple-ref (array-ref v 0) 0)).b))
      [(V.Big s)
        (begin
          (set! (deref (deref (tuple-ref (array-ref v i) 0)).b) (V.Small 1))
          (deref s.p))]
      [(V.Small k) k])))

(define (arena-box-held-write
  [a : (& (arena.Arena ar))]
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (Q x 1))) 1)
        (tuple (in-arena a (box (Q y 2))) 2))]
    [q (& (deref (tuple-ref (array-ref v 0) 0)))]
    (match (referent q)
      [(V.Big s)
        (begin
          (set! (deref (deref (tuple-ref (array-ref v i) 0)).b) (V.Small 1))
          (deref s.p))]
      [(V.Small k) k])))

(define (arena-box-held-mut-read
  [a : (& (arena.Arena ar))]
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (Q x 1))) 1)
        (tuple (in-arena a (box (Q y 2))) 2))]
    [h (HeldMut (&mut (deref (tuple-ref (array-ref v 0) 0))))]
    (match (& (deref (deref (tuple-ref (array-ref v i) 0)).b))
      [(V.Big s)
        (begin
          (spoil-held h)
          (deref s.p))]
      [(V.Small k) k])))

(defstruct IS
  (:lifetimes p)
  (c (& p V)))

(defstruct JS
  (:lifetimes p q)
  (b (&mut q (IS p))))

(define (pin-ji-dyn-then-named
  [v : (&mut (Array (J r q) 2))]
  [u : (&mut r V)]
  [i : i64]) : i64
  (let
    [r (& (deref (array-ref (deref v) i).b).c)]
    (set! (deref (array-ref (deref v) 0).b) (I u))
    (read r)))

(define (pin-ji-named-then-dyn
  [v : (&mut (Array (J r q) 2))]
  [u : (&mut r V)]
  [i : i64]) : i64
  (let
    [r (& (deref (array-ref (deref v) 0).b).c)]
    (set! (deref (array-ref (deref v) i).b) (I u))
    (read r)))

(define (pin-ji-same-index [v : (&mut (Array (J r q) 2))] [u : (&mut r V)]) : i64
  (let
    [r (& (deref (array-ref (deref v) 0).b).c)]
    (set! (deref (array-ref (deref v) 0).b) (I u))
    (read r)))

(define (pin-jsis-dyn-then-named
  [v : (&mut (Array (JS r q) 2))]
  [u : (& r V)]
  [i : i64]) : i64
  (let
    [r (& (deref (array-ref (deref v) i).b).c)]
    (set! (deref (array-ref (deref v) 0).b).c u)
    (read r)))

(define (pin-jsis-named-then-dyn
  [v : (&mut (Array (JS r q) 2))]
  [u : (& r V)]
  [i : i64]) : i64
  (let
    [r (& (deref (array-ref (deref v) 0).b).c)]
    (set! (deref (array-ref (deref v) i).b).c u)
    (read r)))

(define (pin-jsis-same-index [v : (&mut (Array (JS r q) 2))] [u : (& r V)]) : i64
  (let
    [r (& (deref (array-ref (deref v) 0).b).c)]
    (set! (deref (array-ref (deref v) 0).b).c u)
    (read r)))

(define (pin-ja-dyn-then-named
  [w : (&mut (Array (JA r q) 2))]
  [u : (&mut r V)]
  [i : i64]) : i64
  (let
    [r (& (array-ref (deref (array-ref (deref w) i).b) 0).b)]
    (set! (array-ref (deref (array-ref (deref w) 0).b) 0) (Q u 1))
    (read r)))

(define (pin-ja-named-then-dyn
  [w : (&mut (Array (JA r q) 2))]
  [u : (&mut r V)]
  [i : i64]) : i64
  (let
    [r (& (array-ref (deref (array-ref (deref w) 0).b) 0).b)]
    (set! (array-ref (deref (array-ref (deref w) i).b) 0) (Q u 1))
    (read r)))

(define (pin-ja-same-index [w : (&mut (Array (JA r q) 2))] [u : (&mut r V)]) : i64
  (let
    [r (& (array-ref (deref (array-ref (deref w) 0).b) 0).b)]
    (set! (array-ref (deref (array-ref (deref w) 0).b) 0) (Q u 1))
    (read r)))

(define (main) : i64
  0)