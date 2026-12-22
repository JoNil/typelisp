;; #12628: `set!` of a view gives the variable a new value and never writes the
;; storage it viewed, in a loop, a branch or neither. A field written through a
;; mutable view before that still lands in its owner.
(import stdlib.io)
(import stdlib.iterator)

(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (s S))

(defstruct GG
  (g G)
  (n i64))

(defenum E
  (One G)
  (Same G)
  (Two i64))

(defstruct GE
  (e E)
  (n i64))

(defstruct H
  (xs (Array M 2)))

(defstruct Q
  (:lifetimes r)
  (r (& r i64))
  (x i64)
  (y i64))

(defenum K
  (:lifetimes r)
  (A (Q r))
  (B i64 i64 i64))

(defstruct N
  (:lifetimes r)
  (k (K r))
  (p (Box i64)))

(defstruct GN
  (:lifetimes r)
  (n (N r))
  (z i64))

(define failures : i64
  0)

(define (mk [n : i64]) : S
  (S n 2 3 4))

(define (mm [n : i64]) : M
  (M (mk n) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) (mk n)))

(define (mgg [n : i64]) : GG
  (GG (mg n) n))

(define (next [m : (& M)]) : M
  (mm (+ m.s.a 1)))

(define (write-a [m : (&mut M)] [n : i64]) : unit
  (set! m.s.a n))

(define (kind [k : (& (K r))]) : i64
  (match k
    [(A _) 7]
    [(B _ _ _) 97]))

(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]) : unit
  (when
    (!= got want)
    (io.println "{name}: got {got}, want {want}")
    (set! failures (+ failures 1))))

;; The owner keeps its value.
(define (loop-owner) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (& g).m]
      (for [i (iterator.range 0 2)]
        (set! u (mm (+ i 3))))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (nested-loops) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (& g).m]
      (for [i (iterator.range 0 2)]
        (for [j (iterator.range 0 2)]
          (set! t (+ (* 10 t) u.s.a))
          (set! u (mm (+ i j))))))
    (+ (* 10000 g.m.s.a) t)))

(define (enum-kind) : i64
  (let
    [n : i64 7]
    [g (GN (N (A (Q (& n) 1 2)) (box 4)) 0)]
    [k : i64 0]
    [u (& g).n]
    (while (< k 1)
      (set! u (N (B 4096 4096 4096) (box 3)))
      (set! k (+ k 1)))
    (+ (kind (& g.n.k)) (- (deref u.p) 3))))

(define (enum-kind-mut) : i64
  (let
    [n : i64 7]
    [g (GN (N (A (Q (& n) 1 2)) (box 4)) 0)]
    [u (&mut g).n]
    (set! u (N (B 4096 4096 4096) (box 3)))
    (+ (kind (& g.n.k)) (- (deref u.p) 3))))

(define (annotated [r : (& a G)]) : i64
  (let
    [u : (in a M) r.m]
    (for [i (iterator.range 0 2)]
      (set! u (mm 3)))
    (+ (* 10 r.m.s.a) u.s.a)))

;; Each value read before the next assignment stays what it was.
(define (branch-then-loop) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    [t : i64 0]
    (set!
      u
      (if true
        (mm 5)
        (mm 4)))
    (while (= t 0)
      (let
        [p u.s]
        (set! u (mm 9))
        (set! t p.a)))
    t))

(define (loop-part [first : bool]) : i64
  (let
    [g (mg 5)]
    [u (& g).m]
    [t : i64 0]
    (when
      first
      (set!
        u
        (if first
          (mm 3)
          (mm 4))))
    (for [i (iterator.range 0 2)]
      (let
        [p u.s]
        (set! u (mm 8))
        (set! t (+ (* 10 t) p.a))))
    t))

(define (loop-match-part) : i64
  (let
    [g (mg 5)]
    [u (& g).m]
    [t : i64 0]
    (set!
      u
      (match t
        [0 (mm 3)]
        [_ (mm 4)]))
    (for [i (iterator.range 0 2)]
      (match u.s
        [p
          (set! u (mm 8))
          (set! t (+ (* 10 t) p.a))]))
    t))

(define (loop-owner-part) : i64
  (let
    [g (mg 5)]
    [u (& g).m]
    [t : i64 0]
    (while (= t 0)
      (let
        [p g.m.s]
        (set! u (mm 9))
        (set! t p.a)))
    (+ t (- u.s.a 9))))

;; One arm only: where it is not taken, the view still looks at its owner.
(define (one-arm [c : bool]) : i64
  (let
    [g (mg 5)]
    [o
      (let
        [u (& g).m]
        (when c (set! u (mm 3)))
        u.s)]
    (set! g.m.s.a 9)
    o.a))

(define (one-arm-match [k : i64]) : i64
  (let
    [g (mg 5)]
    [o
      (let
        [u (& g).m]
        (match k
          [1 (set! u (mm 3))]
          [_ unit])
        u.s)]
    (set! g.m.s.a 9)
    o.a))

(define (one-arm-mut [c : bool]) : i64
  (let
    [g (mg 5)]
    [o
      (let
        [u (&mut g).m]
        (when c (set! u (mm 3)))
        u.s)]
    (set! g.m.s.a 9)
    o.a))

(define (one-arm-element [c : bool]) : i64
  (let
    [h (H (array (mm 5) (mm 6)))]
    [o
      (let
        [u (array-ref (& h).xs 0)]
        (when c (set! u (mm 3)))
        u.s)]
    (set! (array-ref h.xs 0).s.a 9)
    o.a))

(define (one-arm-copy [c : bool]) : i64
  (let
    [g (mg 5)]
    [o
      (let
        [u (& g).m]
        [t u]
        (when c (set! t (mm 3)))
        t.s)]
    (set! g.m.s.a 9)
    o.a))

;; A view bound from an assigned view keeps the value it was bound to.
(define (copy-line) : i64
  (let
    [g (mg 5)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t u]
      (set! u (mm 4))
      (+ (* 10 t.s.a) u.s.a))))

(define (copy-loop) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    [t : i64 0]
    (for [i (iterator.range 0 3)]
      (let
        [v u]
        (set! u (mm (+ i 3)))
        (set! t (+ (* 10 t) v.s.a))))
    (+ (* 10 t) u.s.a)))

(define (copy-loop-mut) : i64
  (let
    [g (mg 1)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (for [i (iterator.range 0 2)]
        (let
          [v u]
          (set! v.s.a (+ i 7))
          (set! u (mm (+ i 3)))
          (set! t (+ (* 10 t) v.s.a)))))
    (+ (* 100 g.m.s.a) t)))

(define (view-of-view) : i64
  (let
    [g (mgg 5)]
    [u (& g).g]
    [v u.m]
    (for [i (iterator.range 0 2)]
      (set! u (mg 9)))
    (+ (* 10 v.s.a) u.m.s.a)))

(define (from-view) : i64
  (let
    [g (mg 5)]
    [h (mg 3)]
    [u (& h).m]
    [v (& g).m]
    (for [i (iterator.range 0 2)]
      (set! u v))
    (+ (* 100 h.m.s.a) (+ (* 10 u.s.a) g.m.s.a))))

;; The storage a view still looks at may be borrowed for as long as its owner.
(define (part-of [r : (& a G)] [c : bool]) : (& a S)
  (let
    [u r.m]
    [t u]
    (when c (set! u (mm 1)))
    (& t.s)))

(define (borrowed-part) : i64
  (let
    [g (mg 5)]
    [q (part-of (& g) false)]
    [_other (mg 8)]
    q.a))

;; The new value reads the view.
(define (value-reads-call) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (& g).m]
      (for [i (iterator.range 0 3)]
        (set! u (next (& u))))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (value-reads-parts) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (& g).m]
      (for [i (iterator.range 0 3)]
        (set! u (M (S (+ u.s.a 1) u.s.a u.s.b u.s.c) (box 1))))
      (set! t (+ (* 10 u.s.a) (+ u.s.b (+ u.s.c u.s.d)))))
    (+ (* 100 g.m.s.a) t)))

;; Match binders are views as well.
(define (binder-field) : i64
  (let
    [g (mgg 5)]
    [r (& g)]
    [t : i64 0]
    (match r.g
      [(G m _)
        (for [i (iterator.range 0 2)]
          (set! m (mm 3)))
        (set! t m.s.a)])
    (+ (* 10 g.g.m.s.a) t)))

(define (enum-value [e : (& E)]) : i64
  (match e
    [(One h) h.m.s.a]
    [(Same h) h.m.s.a]
    [(Two n) n]))

(define (binder-payload) : i64
  (let
    [g (GE (One (mg 5)) 1)]
    [r (& g)]
    [t : i64 0]
    (match r.e
      [(One h)
        (for [i (iterator.range 0 2)]
          (set! h (mg 3)))
        (set! t h.m.s.a)]
      [_ unit])
    (+ (* 10 (enum-value (& g.e))) t)))

(define (g-value [g : (& G)]) : i64
  g.m.s.a)

(define (binder-either [c : bool]) : i64
  (let
    [g (GE (Same (mg 5)) 1)]
    [r (& g)]
    [t : i64 0]
    (match r.e
      [(or (One h) (Same h))
        (for [i (iterator.range 0 2)]
          (set! t (+ (* 10 t) (g-value (& h))))
          (when c (set! h (mg (+ i 3)))))
        (set! t (+ (* 10 t) (g-value (& h))))]
      [(Two _) unit])
    (+ (* 1000 (enum-value (& g.e))) t)))

;; What is written through a mutable view before its `set!` is the owner's.
(define (write-then-set) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (set! u.s.a 7)
      (for [i (iterator.range 0 2)]
        (set! u (mm 3)))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (write-in-loop) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (for [i (iterator.range 0 3)]
        (set! u.s.a (+ i 7))
        (set! u (mm 1)))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (replace-then-set) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      [old (replace! u.s (mk 7))]
      (for [i (iterator.range 0 2)]
        (set! u (mm 3)))
      (set! t (+ (* 10 old.a) u.s.a)))
    (+ (* 100 g.m.s.a) t)))

(define (lend-then-set) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (write-a (&mut u) 7)
      (for [i (iterator.range 0 2)]
        (set! u (mm 3)))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (write-copy) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      [v u]
      (set! v.s.a 7)
      (set! u (mm 3))
      (set! t v.s.a))
    (+ (* 10 g.m.s.a) t)))

;; The place is chosen before the value runs: it is the owner's field.
(define (pending-write) : i64
  (let
    [g (mg 5)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (set!
        u.s.a
        (begin
          (set! u (mm 3))
          7))
      (set! t u.s.a))
    (+ (* 10 g.m.s.a) t)))

(define (main) : i64
  (begin
    (check "loop owner" (loop-owner) 54)
    (check "nested loops" (nested-loops) 55011)
    (check "enum kind" (enum-kind) 7)
    (check "enum kind mut" (enum-kind-mut) 7)
    (let
      [g (mg 5)]
      (check "annotated" (annotated (& g)) 53))
    (check "branch then loop" (branch-then-loop) 5)
    (check "loop part" (loop-part false) 58)
    (check "loop part first" (loop-part true) 38)
    (check "loop match part" (loop-match-part) 38)
    (check "loop owner part" (loop-owner-part) 5)
    (check "one arm" (one-arm false) 5)
    (check "one arm taken" (one-arm true) 3)
    (check "one arm match" (one-arm-match 2) 5)
    (check "one arm mut" (one-arm-mut false) 5)
    (check "one arm element" (one-arm-element false) 5)
    (check "one arm copy" (one-arm-copy false) 5)
    (check "one arm copy taken" (one-arm-copy true) 3)
    (check "copy line" (copy-line) 34)
    (check "copy loop" (copy-loop) 1345)
    (check "copy loop mut" (copy-loop-mut) 778)
    (check "view of view" (view-of-view) 59)
    (check "from view" (from-view) 355)
    (check "borrowed part" (borrowed-part) 5)
    (check "value reads call" (value-reads-call) 58)
    (check "value reads parts" (value-reads-parts) 598)
    (check "binder field" (binder-field) 53)
    (check "binder payload" (binder-payload) 53)
    (check "binder either" (binder-either true) 5534)
    (check "binder either kept" (binder-either false) 5555)
    (check "write then set" (write-then-set) 73)
    (check "write in loop" (write-in-loop) 71)
    (check "replace then set" (replace-then-set) 753)
    (check "lend then set" (lend-then-set) 73)
    (check "write copy" (write-copy) 77)
    (check "pending write" (pending-write) 73)
    (if (= failures 0)
      42
      1)))