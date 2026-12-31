;; #13323: an unnamed element `v[i]` may be any element, so what a `&mut` in it
;; refers to is also what the one in `v[0]` refers to. Every function changes a
;; `V.Big` to `V.Small` while a borrow of its contents made through the other
;; element is in use.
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

(defstruct QA
  (:lifetimes p)
  (a (Array (Q p) 1))
  (n i64))

(defstruct I
  (:lifetimes p)
  (c (&mut p V)))

(defstruct J
  (:lifetimes p q)
  (b (&mut q (I p))))

(define (read [r : (& V)]) : i64
  (match r
    [(V.Big s) (deref s.p)]
    [(V.Small n) n]))

(define (spoil [w : (&mut V)]) : i64
  (set! (deref w) (V.Small 1))
  0)

(define (literal-then-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    [_k (spoil (&mut (deref (array-ref v i).b)))]
    (read z)))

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

(define (nested-inner [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) 0).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v 0) i).b)))]
    (read z)))

(define (nested-outer [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) 0).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v i) 0).b)))]
    (read z)))

(define (nested-both [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) 0).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v i) i).b)))]
    (read z)))

(define (nested-crossed [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) i).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v i) 0).b)))]
    (read z)))

(define (nested-dynamic-first [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v i) 0).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v 0) 0).b)))]
    (read z)))

(define (struct-in-tuple [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Tuple (Q r) i64) 2)
      (array (tuple (Q x 1) 1) (tuple (Q y 2) 2))]
    [z (& (deref (tuple-ref (array-ref v 0) 0).b))]
    [_k (spoil (&mut (deref (tuple-ref (array-ref v i) 0).b)))]
    (read z)))

(define (struct-in-struct [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (QQ r) 2) (array (QQ (Q x 1) 1) (QQ (Q y 2) 2))]
    [z (& (deref (array-ref v 0).q.b))]
    [_k (spoil (&mut (deref (array-ref v i).q.b)))]
    (read z)))

(define (array-in-element [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (QA r) 2) (array (QA (array (Q x 1)) 1) (QA (array (Q y 2)) 2))]
    [z (& (deref (array-ref (array-ref v i).a 0).b))]
    [_k (spoil (&mut (deref (array-ref (array-ref v 0).a i).b)))]
    (read z)))

(define (array-field [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (QA r) (QA (array (Q x 1)) 1)]
    [z (& (deref (array-ref v.a 0).b))]
    [_k (spoil (&mut (deref (array-ref v.a i).b)))]
    (read z)))

(define (boxed-array [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Box (Array (Q r) 2)) (box (array (Q x 1) (Q y 2)))]
    [z (& (deref (array-ref (deref v) 0).b))]
    [_k (spoil (&mut (deref (array-ref (deref v) i).b)))]
    (read z)))

(define (boxed-element [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Tuple (Box (Q r)) i64) 2)
      (array (tuple (box (Q x 1)) 1) (tuple (box (Q y 2)) 2))]
    [z (& (deref (deref (tuple-ref (array-ref v 0) 0)).b))]
    [_k (spoil (&mut (deref (deref (tuple-ref (array-ref v i) 0)).b)))]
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

(define (behind-two-references-dynamic-first
  [x : (&mut q (I r))]
  [y : (&mut q (I r))]
  [i : i64]) : i64
  (let
    [v : (Array (J r q) 2) (array (J x) (J y))]
    [z (& (deref (deref (array-ref v i).b).c))]
    [_k (spoil (&mut (deref (deref (array-ref v 0).b).c)))]
    (read z)))

(define (store-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read z)))

(define (replace-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    [_k (replace! (deref (array-ref v i).b) (V.Small 1))]
    (read z)))

(define (read-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [w (&mut (deref (array-ref v 0).b))]
    [k (read (& (deref (array-ref v i).b)))]
    (set! (deref w) (V.Small 1))
    k))

(define (loop-store-dynamic [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    [k : i64 0]
    [t : i64 0]
    (while (< k 2)
      (+= t (read z))
      (set! (deref (array-ref v i).b) (V.Small 1))
      (+= k 1))
    t))

(define (store-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    (set! (deref (array-ref v 0).b) (V.Small 1))
    (read z)))

(define (replace-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [_k (replace! (deref (array-ref v 0).b) (V.Small 1))]
    (read z)))

(define (read-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [w (&mut (deref (array-ref v i).b))]
    [k (read (& (deref (array-ref v 0).b)))]
    (set! (deref w) (V.Small 1))
    k))

(define (loop-store-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [k : i64 0]
    [t : i64 0]
    (while (< k 2)
      (+= t (read z))
      (set! (deref (array-ref v 0).b) (V.Small 1))
      (+= k 1))
    t))

(define (move-reference [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [m (array-ref v 0).b]
    (spoil m)
    (read z)))

(define (move-element [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [m (array-ref v 0)]
    (spoil m.b)
    (read z)))

(define (borrow-element [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    [m (&mut (array-ref v 0))]
    (set! (deref (deref m).b) (V.Small 1))
    (read z)))

(define (either-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z
      (if (> i 5)
        (& (deref (array-ref v 0).b))
        (& (deref (array-ref v 1).b)))]
    [_k (spoil (&mut (deref (array-ref v i).b)))]
    (read z)))

(define (arena-box-literal-then-dynamic [a : (& (arena.Arena r))] [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (V.Big (S (box 42))))) 1)
        (tuple (in-arena a (box (V.Small 0))) 2))]
    [z (& (deref (tuple-ref (array-ref v 0) 0)))]
    [_k (spoil (&mut (deref (tuple-ref (array-ref v i) 0))))]
    (read z)))

(define (arena-box-dynamic-then-literal [a : (& (arena.Arena r))] [i : i64]) : i64
  (let
    [v
      (array
        (tuple (in-arena a (box (V.Big (S (box 42))))) 1)
        (tuple (in-arena a (box (V.Small 0))) 2))]
    [z (& (deref (tuple-ref (array-ref v i) 0)))]
    [_k (spoil (&mut (deref (tuple-ref (array-ref v 0) 0))))]
    (read z)))

;; The borrow in use reaches `z` through a join of two views.
(define (join-literal-then-dynamic
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]
  [c : bool]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [m (&mut (deref (array-ref v 0).b))]
    [z
      (if c
        m
        m)]
    [_k (spoil (&mut (deref (array-ref v i).b)))]
    (read (& (deref z)))))

(define (match-dynamic-then-literal
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]
  [c : bool]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z
      (match c
        [true (& (deref (array-ref v i).b))]
        [false (& (deref (array-ref v 1).b))])]
    [_k (spoil (&mut (deref (array-ref v 0).b)))]
    (read z)))

(define (main) : i64
  0)